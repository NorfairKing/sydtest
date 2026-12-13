{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

-- | What a per-spec mutation check needs to know about a package, read from
-- its @.cabal@ file with the Cabal library, the way Cabal itself reads it to
-- build the package.
module Test.Syd.Mutation.Driver.CabalPackage
  ( CabalPackage (..),
    CabalComponent (..),
    CabalTestSuite (..),
    readCabalPackage,
    cabalPackageFromDescription,
    componentDependsOn,
    pathsModuleName,
    renderPathsModule,
  )
where

import Data.List (intercalate)
import qualified Data.Text as T
import Distribution.Compiler (AbiTag (..), CompilerFlavor (..), CompilerId (..), PerCompilerFlavor (..), unknownCompilerInfo)
import qualified Distribution.ModuleName as Cabal
import Distribution.PackageDescription.Configuration (finalizePD)
import Distribution.Pretty (prettyShow)
import Distribution.Simple.Glob (matchDirFileGlob)
import Distribution.Simple.PackageDescription (readGenericPackageDescription)
import Distribution.System (buildPlatform)
import Distribution.Types.BuildInfo (BuildInfo (..))
import Distribution.Types.ComponentRequestedSpec (ComponentRequestedSpec (..))
import Distribution.Types.Dependency (depPkgName)
import Distribution.Types.Flag (mkFlagAssignment)
import Distribution.Types.Library (Library (..))
import Distribution.Types.PackageDescription (PackageDescription (..))
import Distribution.Types.PackageId (PackageIdentifier (..))
import Distribution.Types.PackageName (unPackageName)
import Distribution.Types.TestSuite (TestSuite (..))
import Distribution.Types.TestSuiteInterface (TestSuiteInterface (..))
import Distribution.Types.UnqualComponentName (unUnqualComponentName)
import Distribution.Types.Version (Version, versionNumbers)
import Distribution.Utils.Path (getSymbolicPath, makeSymbolicPath)
import Distribution.Verbosity (silent)
import Path
import Test.Syd.Mutation.Driver.ModuleGraph (ModuleName (..))

-- | A package as Cabal would build it on this machine with its default
-- flags.
data CabalPackage = CabalPackage
  { cabalPackageName :: !String,
    cabalPackageVersion :: !Version,
    -- | The @.cabal@ file, relative to the package's directory.
    cabalPackageCabalFile :: !(Path Rel File),
    -- | Every file the package ships other than its modules: its
    -- @extra-source-files@, @extra-doc-files@, @data-files@ and license
    -- files, relative to the package's directory.
    -- Template Haskell may read any of them while compiling, and a test
    -- may read any of them while it runs.
    cabalPackageShippedFiles :: ![Path Rel File],
    -- | Where the @data-files@ are, relative to the package's directory.
    cabalPackageDataDir :: !(Path Rel Dir),
    cabalPackageLibrary :: !(Maybe CabalComponent),
    cabalPackageTestSuites :: ![CabalTestSuite]
  }
  deriving (Show, Eq)

-- | One component, with what GHC needs to compile its modules as Cabal
-- would.
data CabalComponent = CabalComponent
  { cabalComponentSourceDirs :: ![Path Rel Dir],
    -- | Every module of the component, including the ones Cabal generates.
    cabalComponentModules :: ![ModuleName],
    -- | The modules Cabal generates, such as @Paths_@.
    cabalComponentAutogenModules :: ![ModuleName],
    cabalComponentIncludeDirs :: ![Path Rel Dir],
    -- | The default language and extensions, the C preprocessor options and
    -- the GHC options, as GHC flags.
    cabalComponentGhcFlags :: ![String],
    -- | The packages it depends on, by name.
    cabalComponentDependencies :: ![String]
  }
  deriving (Show, Eq)

data CabalTestSuite = CabalTestSuite
  { cabalTestSuiteName :: !String,
    -- | The suite's main, relative to one of its source directories.
    cabalTestSuiteMainIs :: !(Path Rel File),
    cabalTestSuiteComponent :: !CabalComponent
  }
  deriving (Show, Eq)

-- | Read and resolve a package description: every conditional is decided for
-- this platform, the given GHC version and the package's default flags.
readCabalPackage :: Version -> Path Abs Dir -> Path Rel File -> IO CabalPackage
readCabalPackage ghcVersion packageDir cabalFile = do
  let cabalPath = fromAbsFile (packageDir </> cabalFile)
  gpd <- readGenericPackageDescription silent Nothing (makeSymbolicPath cabalPath)
  pd <-
    either
      (\missing -> fail (unwords ["Could not resolve", cabalPath, "for this platform:", show (map prettyShow missing)]))
      (pure . fst)
      ( finalizePD
          (mkFlagAssignment [])
          ComponentRequestedSpec {testsRequested = True, benchmarksRequested = False}
          (const True)
          buildPlatform
          (unknownCompilerInfo (CompilerId GHC ghcVersion) NoAbiTag)
          []
          gpd
      )
  shippedFiles <- shippedFilesOf packageDir pd
  either fail pure (cabalPackageFromDescription cabalFile shippedFiles pd)

-- | The files a package ships, by expanding its globs in its directory as
-- Cabal does.
shippedFilesOf :: Path Abs Dir -> PackageDescription -> IO [Path Rel File]
shippedFilesOf packageDir pd = do
  let matchIn :: Path Abs Dir -> [FilePath] -> IO [Path Rel File]
      matchIn dir globs = do
        matches <-
          concat
            <$> mapM
              (\g -> map getSymbolicPath <$> matchDirFileGlob silent (specVersion pd) (Just (makeSymbolicPath (fromAbsDir dir))) (makeSymbolicPath g))
              globs
        mapM parseRelFile matches
  dataDirRel <- either fail pure (relDirOf "data directory" (getSymbolicPath (dataDir pd)))
  packageFiles <-
    matchIn packageDir $
      map getSymbolicPath (extraSrcFiles pd)
        ++ map getSymbolicPath (extraDocFiles pd)
        ++ map getSymbolicPath (licenseFiles pd)
  dataFilesFound <- matchIn (packageDir </> dataDirRel) (map getSymbolicPath (dataFiles pd))
  pure (packageFiles ++ map (dataDirRel </>) dataFilesFound)

-- | The parts of a resolved package description this check uses.
cabalPackageFromDescription :: Path Rel File -> [Path Rel File] -> PackageDescription -> Either String CabalPackage
cabalPackageFromDescription cabalFile shippedFiles pd = do
  dataDirRel <- relDirOf "data directory" (getSymbolicPath (dataDir pd))
  library' <- traverse libraryComponent (library pd)
  suites <- mapM testSuiteOf (filter (buildable . testBuildInfo) (testSuites pd))
  let pkg =
        CabalPackage
          { cabalPackageName = unPackageName (pkgName (package pd)),
            cabalPackageVersion = pkgVersion (package pd),
            cabalPackageCabalFile = cabalFile,
            cabalPackageShippedFiles = shippedFiles,
            cabalPackageDataDir = dataDirRel,
            cabalPackageLibrary = library',
            cabalPackageTestSuites = suites
          }
  -- Cabal generates the Paths_ module of any component that lists it, even
  -- when an older cabal-version does not say that it is generated.
  let withPaths c =
        if pathsModuleName pkg `elem` cabalComponentModules c && pathsModuleName pkg `notElem` cabalComponentAutogenModules c
          then c {cabalComponentAutogenModules = pathsModuleName pkg : cabalComponentAutogenModules c}
          else c
  pure
    pkg
      { cabalPackageLibrary = withPaths <$> library',
        cabalPackageTestSuites = map (\s -> s {cabalTestSuiteComponent = withPaths (cabalTestSuiteComponent s)}) suites
      }
  where
    libraryComponent :: Library -> Either String CabalComponent
    libraryComponent lib = do
      component <- componentOf (libBuildInfo lib)
      pure component {cabalComponentModules = map toModuleName (exposedModules lib) ++ cabalComponentModules component}
    testSuiteOf :: TestSuite -> Either String CabalTestSuite
    testSuiteOf ts = case testInterface ts of
      TestSuiteExeV10 _ mainIs -> do
        mainRel <- maybe (Left (unwords ["Not a relative main-is:", show (getSymbolicPath mainIs)])) Right (parseRelFile (getSymbolicPath mainIs))
        component <- componentOf (testBuildInfo ts)
        pure
          CabalTestSuite
            { cabalTestSuiteName = unUnqualComponentName (testName ts),
              cabalTestSuiteMainIs = mainRel,
              cabalTestSuiteComponent = component
            }
      other -> Left (unwords ["Only exitcode-stdio-1.0 test suites are supported, not", show other])

componentOf :: BuildInfo -> Either String CabalComponent
componentOf bi = do
  let unsupported =
        [ field
        | (field, present) <-
            [ ("c-sources", not (null (cSources bi))),
              ("cxx-sources", not (null (cxxSources bi))),
              ("asm-sources", not (null (asmSources bi))),
              ("cmm-sources", not (null (cmmSources bi))),
              ("js-sources", not (null (jsSources bi))),
              ("virtual-modules", not (null (virtualModules bi))),
              ("mixins", not (null (mixins bi)))
            ],
          present
        ]
  if not (null unsupported)
    then Left (unwords ["A component uses fields that the per-spec mutation check does not support:", intercalate ", " unsupported])
    else do
      sourceDirs <- mapM (relDirOf "source directory" . getSymbolicPath) (hsSourceDirs bi)
      includeDirs' <- mapM (relDirOf "include directory" . getSymbolicPath) (includeDirs bi)
      pure
        CabalComponent
          { cabalComponentSourceDirs = sourceDirs,
            cabalComponentModules = map toModuleName (otherModules bi),
            cabalComponentAutogenModules = map toModuleName (autogenModules bi),
            cabalComponentIncludeDirs = includeDirs',
            cabalComponentGhcFlags = ghcFlagsOf bi,
            cabalComponentDependencies = map (unPackageName . depPkgName) (targetBuildDepends bi)
          }

-- | Cabal writes the package's own directory as an empty path or as @.@.
relDirOf :: String -> FilePath -> Either String (Path Rel Dir)
relDirOf what = \case
  "" -> Right [reldir|.|]
  "." -> Right [reldir|.|]
  d -> maybe (Left (unwords ["Not a relative", what ++ ":", show d])) Right (parseRelDir d)

-- | The flags Cabal hands GHC for a component's language, C preprocessor
-- and GHC options, in the order Cabal puts them.
ghcFlagsOf :: BuildInfo -> [String]
ghcFlagsOf bi =
  let PerCompilerFlavor ghcOptions _ = options bi
   in concat
        [ map (("-X" ++) . prettyShow) (maybe [] pure (defaultLanguage bi)),
          map (("-X" ++) . prettyShow) (defaultExtensions bi ++ oldExtensions bi),
          map ("-optP" ++) (cppOptions bi),
          ghcOptions
        ]

toModuleName :: Cabal.ModuleName -> ModuleName
toModuleName = ModuleName . T.pack . prettyShow

-- | Whether a component depends on a package, by name.
componentDependsOn :: CabalComponent -> String -> Bool
componentDependsOn c pkg = pkg `elem` cabalComponentDependencies c

-- | The name of the @Paths_@ module Cabal generates for a package.
pathsModuleName :: CabalPackage -> ModuleName
pathsModuleName pkg =
  ModuleName (T.pack ("Paths_" ++ map (\c -> if c == '-' then '_' else c) (cabalPackageName pkg)))

-- | A @Paths_@ module with what Cabal's has that does not depend on where
-- the package is installed: its version, and its data files, which are read
-- from the given directory unless the package's @_datadir@ environment
-- variable says otherwise, as with Cabal's.
-- A module that uses another of its functions fails to compile.
renderPathsModule :: CabalPackage -> Path Abs Dir -> String
renderPathsModule pkg@CabalPackage {..} dataDirectory =
  let envVar = map (\c -> if c == '-' then '_' else c) cabalPackageName ++ "_datadir"
   in unlines
        [ "{-# OPTIONS_GHC -w #-}",
          "module " ++ T.unpack (moduleNameText (pathsModuleName pkg)),
          "  ( version,",
          "    getDataDir,",
          "    getDataFileName,",
          "  )",
          "where",
          "",
          "import qualified Control.Exception as Exception",
          "import Data.Version (Version (..))",
          "import System.Environment (getEnv)",
          "",
          "version :: Version",
          "version = Version " ++ show (versionNumbers cabalPackageVersion) ++ " []",
          "",
          "getDataDir :: IO FilePath",
          "getDataDir = Exception.catch (getEnv " ++ show envVar ++ ") (\\e -> const (pure " ++ show (fromAbsDir dataDirectory) ++ ") (e :: Exception.IOException))",
          "",
          "getDataFileName :: FilePath -> IO FilePath",
          "getDataFileName name = do",
          "  dir <- getDataDir",
          "  pure (dir ++ \"/\" ++ name)"
        ]
