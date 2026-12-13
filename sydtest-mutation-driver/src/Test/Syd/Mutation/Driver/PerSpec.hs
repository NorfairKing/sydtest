{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

-- | The @per-spec-closures@ subcommand: split a library and its test suite
-- into one source tree per spec module, holding only the files of that spec's
-- import closure, so that a build of one spec depends on nothing else.
--
-- A spec that does not import a module, directly or not, cannot execute it,
-- so it cannot cover or kill that module's mutations: splitting loses no
-- verdict.
--
-- What the packages consist of, and how each of their components is
-- compiled, is read from their @.cabal@ files, so that every closure is
-- compiled the way Cabal compiles the packages.
module Test.Syd.Mutation.Driver.PerSpec
  ( runPerSpecClosures,
    PerSpecPackages (..),
    perSpecPackages,
    Component (..),
    autogenDir,
    componentOwns,
    specModuleOf,
    Closure (..),
    specClosure,
    unreachedClosure,
    graphJSON,
    unreachedJSON,
  )
where

import Autodocodec (encodeJSONViaCodec)
import Control.Monad (forM, forM_, guard, unless, when)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Foldable (for_)
import Data.List (find, isPrefixOf, isSuffixOf, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Distribution.Parsec (simpleParsec)
import Distribution.Types.Version (Version)
import Path
import Path.IO (copyDirRecur', copyFile, doesFileExist, ensureDir, withSystemTempDir)
import System.Exit (ExitCode (..), die)
import System.FilePath (splitDirectories)
import System.Process.Typed (nullStream, proc, readProcessStdout_, runProcess, runProcess_, setStderr, setStdout, setWorkingDir)
import Test.Syd.Mutation.Driver.CabalPackage
import Test.Syd.Mutation.Driver.Components (findCabalFile)
import Test.Syd.Mutation.Driver.ModuleGraph
import Test.Syd.Mutation.Driver.OptParse (ModuleOverride (..), PackageSource (..), PerSpecClosuresSettings (..), SpecOutput (..))
import Test.Syd.Mutation.Driver.PerSpecPlan

-- | The two packages of a per-spec mutation check, and the components of
-- them that it compiles.
data PerSpecPackages = PerSpecPackages
  { perSpecLibraryPackage :: !CabalPackage,
    perSpecLibrary :: !CabalComponent,
    perSpecTestPackage :: !CabalPackage,
    -- | The test package's own library, if it has one.
    perSpecTestLibrary :: !(Maybe CabalComponent),
    perSpecTestSuite :: !CabalTestSuite
  }
  deriving (Show, Eq)

-- | Pick the components to compile, and refuse what this check cannot
-- compile as Cabal would.
perSpecPackages :: CabalPackage -> CabalPackage -> Maybe String -> Either String PerSpecPackages
perSpecPackages libraryPackage testPackage mSuite = do
  library <-
    maybe
      (Left (unwords [cabalPackageName libraryPackage, "has no library to test."]))
      Right
      (cabalPackageLibrary libraryPackage)
  suite <- case (mSuite, cabalPackageTestSuites testPackage) of
    (Nothing, [one]) -> Right one
    (Nothing, suites) ->
      Left (unwords [cabalPackageName testPackage, "has", show (length suites), "test suites; say which one with --test-suite."])
    (Just name, suites) ->
      maybe
        (Left (unwords [cabalPackageName testPackage, "has no test suite called", name]))
        Right
        (find ((== name) . cabalTestSuiteName) suites)
  let packages =
        PerSpecPackages
          { perSpecLibraryPackage = libraryPackage,
            perSpecLibrary = library,
            perSpecTestPackage = testPackage,
            perSpecTestLibrary = cabalPackageLibrary testPackage,
            perSpecTestSuite = suite
          }
  let unsupportedAutogen =
        [ m
        | (pkg, component) <-
            (libraryPackage, library)
              : [(testPackage, c) | c <- cabalTestSuiteComponent suite : maybe [] pure (cabalPackageLibrary testPackage)],
          m <- cabalComponentAutogenModules component,
          m /= pathsModuleName pkg
        ]
  unless (null unsupportedAutogen) $
    Left (unwords ["Only Paths_ modules can be generated, not", show (map moduleNameText unsupportedAutogen)])
  pure packages

-- | The components of the two packages that a closure is compiled from.
data Component
  = -- | The library under test.
    LibraryComponent
  | -- | The test package's own library.
    TestLibraryComponent
  | TestSuiteComponent
  deriving (Show, Eq, Ord, Enum, Bounded)

componentSide :: Component -> SourceSide
componentSide = \case
  LibraryComponent -> LibrarySide
  TestLibraryComponent -> TestSide
  TestSuiteComponent -> TestSide

componentInfo :: PerSpecPackages -> Component -> Maybe CabalComponent
componentInfo PerSpecPackages {..} = \case
  LibraryComponent -> Just perSpecLibrary
  TestLibraryComponent -> perSpecTestLibrary
  TestSuiteComponent -> Just (cabalTestSuiteComponent perSpecTestSuite)

componentUnitId :: Component -> Text
componentUnitId = \case
  LibraryComponent -> "per-spec-library"
  TestLibraryComponent -> "per-spec-test-library"
  TestSuiteComponent -> "per-spec-test-suite"

-- | Where the modules Cabal would generate for a package are written,
-- relative to the package's directory.
autogenDir :: Path Rel Dir
autogenDir = [reldir|per-spec-autogen|]

-- | The generated modules a component compiles itself.
-- The test package's library and suite can both list its @Paths_@ module;
-- the library compiles it, and the suite gets it from there.
componentAutogen :: PerSpecPackages -> Component -> [ModuleName]
componentAutogen packages c =
  let own = maybe [] cabalComponentAutogenModules (componentInfo packages c)
   in case c of
        TestSuiteComponent -> filter (`notElem` maybe [] cabalComponentAutogenModules (perSpecTestLibrary packages)) own
        _ -> own

-- | Where GHC looks for a component's own modules, relative to its
-- package's directory.
componentSearchDirs :: PerSpecPackages -> Component -> [Path Rel Dir]
componentSearchDirs packages c =
  maybe [] cabalComponentSourceDirs (componentInfo packages c)
    ++ [autogenDir | not (null (componentAutogen packages c))]

-- | The components a component depends on, in the order GHC should look
-- for an imported module in them: its own first.
componentImports :: PerSpecPackages -> Component -> [Component]
componentImports packages@PerSpecPackages {..} c =
  let dependsOn pkg = maybe False (`componentDependsOn` cabalPackageName pkg) (componentInfo packages c)
   in c
        : [TestLibraryComponent | c == TestSuiteComponent, isJust perSpecTestLibrary, dependsOn perSpecTestPackage]
        ++ [LibraryComponent | c /= LibraryComponent, dependsOn perSpecLibraryPackage]

-- | Whether a module that GHC found is one of a component's.
componentOwns :: PerSpecPackages -> Component -> ModuleName -> ModuleNode -> Bool
componentOwns packages c m node =
  let ownFile (SourceFile side path) =
        side == componentSide c
          && ( any (`isUnder` path) (maybe [] cabalComponentSourceDirs (componentInfo packages c))
                 || (autogenDir `isUnder` path && m `elem` componentAutogen packages c)
             )
   in not (Set.null (moduleNodeFiles node)) && all ownFile (moduleNodeFiles node)

isUnder :: Path Rel Dir -> Path Rel File -> Bool
isUnder dir file = dir == [reldir|.|] || isProperPrefixOf dir file

-- | The spec module that a file of the test package is, if the suite's main
-- finds it.
-- sydtest-discover finds every Haskell file in a non-hidden directory under
-- the main's own directory, other than the main, whose name ends in @Spec@.
specModuleOf ::
  -- | The source directory that holds the suite's main.
  Path Rel Dir ->
  -- | The suite's main, relative to that directory.
  Path Rel File ->
  -- | The candidate, relative to the test package's directory.
  Path Rel File ->
  Maybe ModuleName
specModuleOf sourceDir mainIs candidate = do
  rel <-
    if sourceDir == [reldir|.|]
      then Just candidate
      else stripProperPrefix sourceDir candidate
  guard (rel /= mainIs)
  guard (parent mainIs `isUnder` rel)
  let components = splitDirectories (fromRelFile rel)
  guard (not (any ("." `isPrefixOf`) components))
  let name = toFilePath (filename rel)
  guard ("Spec.hs" `isSuffixOf` name && name /= "Spec.hs")
  moduleNameOfRelFile rel

-- | What goes into one closure output: its plan, and the files of the two
-- packages it needs.
data Closure = Closure
  { closurePlan :: !ClosurePlan,
    closureSourceFiles :: !(Set SourceFile)
  }
  deriving (Show, Eq)

nothingToBuild :: NothingToBuild -> Closure
nothingToBuild reason = Closure (ClosureNothingToBuild reason) Set.empty

-- | A spec's closure: the suite's main and the spec's import closure,
-- compiled as Cabal compiles their components.
-- A spec that reaches none of the library's modules cannot cover any
-- mutation, so there is nothing to build for it.
--
-- The suite's main is not in the module graph: it is a preprocessor stub
-- that finds the specs next to it, so it gets only the specs that are
-- copied, which is this one.
specClosure :: PerSpecPackages -> ModuleGraph -> SourceFile -> ModuleName -> Closure
specClosure packages graph testMain specModule =
  let closure = moduleClosure graph (Set.singleton specModule)
      byComponent = componentModules packages graph closure
      present c = maybe False (not . Set.null) (Map.lookup c byComponent)
      targetsOf c = maybe [] (map moduleNameText . Set.toAscList) (Map.lookup c byComponent)
      units =
        [ unitPlanOf packages present c (targetsOf c ++ [T.pack (fromRelFile (sourceFilePath testMain)) | c == TestSuiteComponent])
        | c <- [minBound .. maxBound],
          present c || c == TestSuiteComponent
        ]
   in if not (present LibraryComponent)
        then nothingToBuild ReachesNoLibraryModule
        else
          Closure
            { closurePlan =
                ClosureBuild
                  BuildPlan
                    { buildPlanUnits = units,
                      buildPlanExecutable =
                        Just
                          ExecutablePlan
                            { executablePlanName = T.pack (cabalTestSuiteName (perSpecTestSuite packages)),
                              executablePlanLinkFlags = linkFlags packages units
                            }
                    },
              closureSourceFiles =
                Set.unions
                  [ Set.insert testMain (closureFiles graph closure),
                    packageFiles LibrarySide (perSpecLibraryPackage packages),
                    packageFiles TestSide (perSpecTestPackage packages)
                  ]
            }

-- | The library modules that no spec imports, with their own closures.
-- Every mutation in them is uncovered; compiling them is how to find out
-- which mutations those are.
unreachedClosure :: PerSpecPackages -> ModuleGraph -> Set ModuleName -> Closure
unreachedClosure packages graph specs =
  let unreached = libraryModules graph `Set.difference` moduleClosure graph specs
      closure = moduleClosure graph unreached
   in if Set.null unreached
        then nothingToBuild EveryLibraryModuleIsReached
        else
          Closure
            { closurePlan =
                ClosureBuild
                  BuildPlan
                    { buildPlanUnits =
                        [ unitPlanOf
                            packages
                            (== LibraryComponent)
                            LibraryComponent
                            (map moduleNameText (Set.toAscList closure))
                        ],
                      buildPlanExecutable = Nothing
                    },
              closureSourceFiles =
                Set.union
                  (closureFiles graph closure)
                  (packageFiles LibrarySide (perSpecLibraryPackage packages))
            }

-- | The modules of a set that belong to each component.
componentModules :: PerSpecPackages -> ModuleGraph -> Set ModuleName -> Map Component (Set ModuleName)
componentModules packages (ModuleGraph nodes) modules =
  Map.fromListWith
    Set.union
    [ (c, Set.singleton m)
    | m <- Set.toList modules,
      Just node <- [Map.lookup m nodes],
      c <- [minBound .. maxBound],
      componentOwns packages c m node
    ]

-- | The files of a package that are not modules: its @.cabal@ file, which
-- Template Haskell looks for to find the package's directory, and the files
-- it ships.
packageFiles :: SourceSide -> CabalPackage -> Set SourceFile
packageFiles side pkg =
  Set.fromList (map (SourceFile side) (cabalPackageCabalFile pkg : cabalPackageShippedFiles pkg))

-- | The packages a component depends on, other than the two compiled here.
componentExternalDependencies :: PerSpecPackages -> Component -> [String]
componentExternalDependencies packages@PerSpecPackages {..} c =
  let homePackages = [cabalPackageName perSpecLibraryPackage, cabalPackageName perSpecTestPackage]
   in filter (`notElem` homePackages) (maybe [] cabalComponentDependencies (componentInfo packages c))

-- | How to compile one component's modules of a closure as a GHC home
-- unit, as Cabal would compile the component: with its own flags, seeing
-- only the packages it depends on.
unitPlanOf :: PerSpecPackages -> (Component -> Bool) -> Component -> [Text] -> UnitPlan
unitPlanOf packages present c targets =
  let info = componentInfo packages c
   in UnitPlan
        { unitPlanId = componentUnitId c,
          unitPlanSide = componentSide c,
          unitPlanInstrumentation = if c == LibraryComponent then Instrumented else NotInstrumented,
          unitPlanDependsOn = [componentUnitId d | d <- drop 1 (componentImports packages c), present d],
          unitPlanFlags =
            map T.pack $
              concat
                [ maybe [] cabalComponentGhcFlags info,
                  map (("-I" ++) . fromRelDir) (maybe [] cabalComponentIncludeDirs info),
                  "-i" : map (("-i" ++) . fromRelDir) (componentSearchDirs packages c),
                  ["-hide-all-packages"],
                  concatMap (\d -> ["-package", d]) (componentExternalDependencies packages c),
                  -- A closure compiles only some of a component's modules,
                  -- so it need not use every package the component does.
                  ["-Wno-unused-packages"]
                ],
          unitPlanTargets = targets
        }

-- | What linking the units' objects into the suite needs: every package any
-- of them depends on, and the suite's own flags, which set its runtime
-- options.
linkFlags :: PerSpecPackages -> [UnitPlan] -> [Text]
linkFlags packages units =
  let packageFlags = nub (concat [pairsOf "-package" (unitPlanFlags u) | u <- units])
   in concatMap (\p -> ["-package", p]) packageFlags
        ++ map T.pack (cabalComponentGhcFlags (cabalTestSuiteComponent (perSpecTestSuite packages)))
  where
    pairsOf flag = \case
      f : v : rest | f == flag -> v : pairsOf flag rest
      _ : rest -> pairsOf flag rest
      [] -> []

-- | Every spec's closure, for looking into what was found.
graphJSON :: ModuleGraph -> Set ModuleName -> LB.ByteString
graphJSON graph specs =
  let closures :: Map Text [Text]
      closures =
        Map.fromList
          [ (moduleNameText s, map moduleNameText (Set.toAscList (moduleClosure graph (Set.singleton s))))
          | s <- Set.toAscList specs
          ]
   in encodeJSONViaCodec closures

-- | The library modules that no spec imports.
unreachedJSON :: ModuleGraph -> Set ModuleName -> LB.ByteString
unreachedJSON graph specs =
  encodeJSONViaCodec
    (map moduleNameText (Set.toAscList (libraryModules graph `Set.difference` moduleClosure graph specs)))

runPerSpecClosures :: PerSpecClosuresSettings -> IO ()
runPerSpecClosures PerSpecClosuresSettings {..} = do
  let PackageSource libraryName libraryDir = perSpecClosuresSettingLibrary
  let PackageSource testName testDir = perSpecClosuresSettingTestPackage
  for_ [libraryName, testName] assertNotInPackageSet
  ghcVersion <- ghcNumericVersion
  libraryPackage <- readPackage ghcVersion perSpecClosuresSettingLibrary
  testPackage <- readPackage ghcVersion perSpecClosuresSettingTestPackage
  packages <- either die pure (perSpecPackages libraryPackage testPackage perSpecClosuresSettingTestSuite)
  let suite = perSpecTestSuite packages
  mainSourceDir <- findMainSourceDir testDir suite
  let testMain = SourceFile TestSide (mainSourceDir </> cabalTestSuiteMainIs suite)
  let candidates = [(specModuleOf mainSourceDir (cabalTestSuiteMainIs suite) specOutputFile, specOutputDir) | SpecOutput {..} <- perSpecClosuresSettingSpecs]
  let specs = Set.fromList (mapMaybe fst candidates)
  withSystemTempDir "per-spec-closures" $ \workDir -> do
    let sourceRoot = workDir </> sourceRootDir
    let sideRoot side = sourceRoot </> sourceSideDir side
    copyDirRecur' libraryDir (sideRoot LibrarySide)
    copyDirRecur' testDir (sideRoot TestSide)
    -- Their contents do not matter to 'ghc -M'; each closure gets its own.
    writeAutogenModules sourceRoot packages [absdir|/per-spec-autogen-placeholder|]
    forM_ perSpecClosuresSettingModuleOverrides $ applyModuleOverride packages sourceRoot
    graph <- dependencyGraph workDir packages (Set.toAscList specs)
    forM_ candidates $ \(mSpec, outDir) ->
      writeClosure packages sourceRoot outDir $
        maybe (nothingToBuild NotASpecOfTheSuite) (specClosure packages graph testMain) mSpec
    writeClosure packages sourceRoot perSpecClosuresSettingUnreachedOutDir (unreachedClosure packages graph specs)
    ensureDir perSpecClosuresSettingGraphOutDir
    LB.writeFile (fromAbsFile (perSpecClosuresSettingGraphOutDir </> [relfile|closures.json|])) (graphJSON graph specs)
    LB.writeFile (fromAbsFile (perSpecClosuresSettingGraphOutDir </> [relfile|unreached.json|])) (unreachedJSON graph specs)

-- | The version of the GHC on the @PATH@, which decides the packages'
-- conditionals on @impl(ghc)@.
ghcNumericVersion :: IO Version
ghcNumericVersion = do
  out <- readProcessStdout_ (proc "ghc" ["--numeric-version"])
  let s = T.unpack (T.strip (TE.decodeUtf8 (LB.toStrict out)))
  maybe (die (unwords ["Not a GHC version:", show s])) pure (simpleParsec s)

readPackage :: Version -> PackageSource -> IO CabalPackage
readPackage ghcVersion (PackageSource name dir) = do
  cabalFile <- findCabalFile name dir
  readCabalPackage ghcVersion dir (filename cabalFile)

-- | The suite's source directory that holds its main, as Cabal finds it.
findMainSourceDir :: Path Abs Dir -> CabalTestSuite -> IO (Path Rel Dir)
findMainSourceDir testDir suite = do
  let dirs = cabalComponentSourceDirs (cabalTestSuiteComponent suite)
  found <- forM dirs $ \d -> do
    exists <- doesFileExist (testDir </> d </> cabalTestSuiteMainIs suite)
    pure [d | exists]
  case concat found of
    d : _ -> pure d
    [] -> die (unwords ["The test suite's main", fromRelFile (cabalTestSuiteMainIs suite), "is in none of its source directories."])

-- | A package that is compiled from source here must not also be in the
-- compiler's package set: GHC would otherwise resolve an import of one of its
-- modules to the uninstrumented package instead of to the source, both in the
-- module graph and when compiling.
assertNotInPackageSet :: String -> IO ()
assertNotInPackageSet pkg = do
  exitCode <-
    runProcess $
      setStdout nullStream $
        setStderr nullStream $
          proc "ghc-pkg" ["describe", pkg]
  case exitCode of
    ExitSuccess ->
      die (unwords [pkg, "is in the package set, probably through a dependency, so its modules would be taken from it instead of from the source."])
    ExitFailure _ -> pure ()

-- | Write the modules Cabal would generate, under 'autogenDir' in their
-- package's directory.
writeAutogenModules :: Path Abs Dir -> PerSpecPackages -> Path Abs Dir -> IO ()
writeAutogenModules sourceRoot packages@PerSpecPackages {..} dataDirectory =
  forM_ [minBound .. maxBound] $ \c ->
    forM_ (componentAutogen packages c) $ \m -> do
      let pkg = case componentSide c of
            LibrarySide -> perSpecLibraryPackage
            TestSide -> perSpecTestPackage
      rel <- either die pure (moduleNameRelFile m)
      let file = sourceRoot </> sourceSideDir (componentSide c) </> autogenDir </> rel
      ensureDir (parent file)
      writeFile (fromAbsFile file) (renderPathsModule pkg dataDirectory)

applyModuleOverride :: PerSpecPackages -> Path Abs Dir -> ModuleOverride -> IO ()
applyModuleOverride packages sourceRoot ModuleOverride {..} = do
  rel <- either die pure (moduleNameRelFile moduleOverrideModule)
  let candidates =
        [ sourceRoot </> sourceSideDir (componentSide c) </> d </> rel
        | c <- [minBound .. maxBound],
          d <- maybe [] cabalComponentSourceDirs (componentInfo packages c)
        ]
  existing <- filterExisting candidates
  case existing of
    target : _ -> copyFile moduleOverrideFile target
    [] -> die (unwords ["There is no module", T.unpack (moduleNameText moduleOverrideModule), "to override."])
  where
    filterExisting = fmap concat . mapM (\f -> (\e -> [f | e]) <$> doesFileExist f)

-- | The module graph of every module a closure can need, from one run of
-- @ghc -M@ per component, each with that component's flags.
dependencyGraph :: Path Abs Dir -> PerSpecPackages -> [ModuleName] -> IO ModuleGraph
dependencyGraph workDir packages specs = do
  let runsFor =
        [ (LibraryComponent, cabalComponentModules (perSpecLibrary packages)),
          (TestSuiteComponent, specs)
        ]
          ++ [(TestLibraryComponent, cabalComponentModules l) | l <- maybe [] pure (perSpecTestLibrary packages)]
  graphs <- forM runsFor $ \(c, roots) -> do
    let makefile = T.unpack (componentUnitId c) ++ ".mk"
    let info = componentInfo packages c
    let sideDir d = sourceSideDir (componentSide d)
    let includeFlags = ["-I" ++ fromRelDir (sourceRootDir </> sideDir c </> i) | i <- maybe [] cabalComponentIncludeDirs info]
    let searchDirs = [sideDir d </> s | d <- componentImports packages c, s <- componentSearchDirs packages d]
    -- GHC also reads the modules of the components this one imports from,
    -- so it has to see their packages too, and only those: two packages can
    -- have a module of the same name.
    -- It does not use all of them for the modules a run reaches.
    let packageFlags =
          "-hide-all-packages"
            : concat [["-package", p] | p <- nub (concatMap (componentExternalDependencies packages) (componentImports packages c))]
            ++ ["-Wno-unused-packages"]
    graph <-
      if null roots
        then pure (ModuleGraph Map.empty)
        else do
          runProcess_ $
            setWorkingDir (fromAbsDir workDir) $
              proc "ghc" (ghcDependArgs makefile (maybe [] cabalComponentGhcFlags info ++ includeFlags ++ packageFlags) searchDirs roots)
          contents <- SB.readFile (fromAbsDir workDir ++ makefile)
          text <- either (die . show) pure (TE.decodeUtf8' contents)
          either die pure (parseDependencyMakefile text)
    pure (componentOwns packages c, graph)
  either die pure (combineDependencyGraphs graphs)

-- | Write one closure output: its plan, and the files it needs under @src@.
-- A generated module is written for this output, so that it can point at
-- the data files copied into it.
writeClosure :: PerSpecPackages -> Path Abs Dir -> Path Abs Dir -> Closure -> IO ()
writeClosure packages sourceRoot outDir Closure {..} = do
  ensureDir outDir
  writeClosurePlan outDir closurePlan
  forM_ (Set.toList closureSourceFiles) $ \f -> do
    let rel = sourceFileUnderRoot f
    let dest = outDir </> sourceRootDir </> rel
    ensureDir (parent dest)
    if autogenDir `isUnder` sourceFilePath f
      then do
        let pkg = case sourceFileSide f of
              LibrarySide -> perSpecLibraryPackage packages
              TestSide -> perSpecTestPackage packages
        let dataDirectory = outDir </> sourceRootDir </> sourceSideDir (sourceFileSide f) </> cabalPackageDataDir pkg
        writeFile (fromAbsFile dest) (renderPathsModule pkg dataDirectory)
      else do
        exists <- doesFileExist (sourceRoot </> rel)
        when exists $ copyFile (sourceRoot </> rel) dest
        unless exists $ die (unwords ["The closure needs", fromRelFile rel, "which is not there."])
