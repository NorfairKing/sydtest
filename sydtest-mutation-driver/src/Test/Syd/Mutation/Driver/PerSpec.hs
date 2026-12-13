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
module Test.Syd.Mutation.Driver.PerSpec
  ( runPerSpecClosures,
    ClosureLayout (..),
    specClosureLayout,
    unreachedClosureLayout,
    renderGhcArgs,
    escapeResponseFileArg,
    graphJSON,
    unreachedJSON,
  )
where

import Autodocodec (encodeJSONViaCodec)
import Control.Monad (filterM, forM_, unless)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Path
import Path.IO (copyFile, doesFileExist, ensureDir, listDirRecurRel, withSystemTempDir)
import System.Exit (ExitCode (..), die)
import System.Process.Typed (nullStream, proc, runProcess, runProcess_, setStderr, setStdout, setWorkingDir)
import Test.Syd.Mutation.Driver.ModuleGraph
import Test.Syd.Mutation.Driver.OptParse (ModuleOverride (..), PerSpecClosuresSettings (..), SpecOutput (..))

-- | What one closure output holds: the files to copy into its source tree,
-- and the GHC arguments that compile them with the right modules
-- instrumented.
data ClosureLayout = ClosureLayout
  { closureLayoutFiles :: !(Set SourceFile),
    -- | The modules the plugin must leave alone: every module of the closure
    -- that is not the library's.
    closureLayoutPluginExceptions :: !(Set ModuleName),
    -- | What to hand GHC to compile.
    closureLayoutTargets :: ![SourceFile]
  }
  deriving (Show, Eq)

-- | The suite's main and one spec's import closure, or 'Nothing' when that
-- closure has none of the library's modules: such a spec cannot cover any
-- mutation, so there is nothing to build for it.
--
-- The suite's main is not in the module graph: it is a preprocessor stub
-- that finds the specs next to it, so it gets only the specs that are
-- copied, which is this one.
-- GHC calls it @Main@, so the plugin must leave @Main@ alone.
specClosureLayout :: ModuleGraph -> SourceFile -> ModuleName -> Maybe ClosureLayout
specClosureLayout graph testMain specModule =
  let closure = moduleClosure graph (Set.singleton specModule)
      (library, other) = Set.partition (isLibraryModule graph) closure
   in if Set.null library
        then Nothing
        else
          Just
            ClosureLayout
              { closureLayoutFiles = Set.insert testMain (closureFiles graph closure),
                closureLayoutPluginExceptions = Set.insert (ModuleName "Main") other,
                closureLayoutTargets = [testMain]
              }

-- | The library modules that no spec imports, with their own closures, or
-- 'Nothing' when every library module is imported by a spec.
-- Every mutation in them is uncovered; compiling them is how to find out
-- which mutations those are.
unreachedClosureLayout :: ModuleGraph -> Set ModuleName -> Maybe ClosureLayout
unreachedClosureLayout graph specs =
  let unreached = libraryModules graph `Set.difference` moduleClosure graph specs
      closure = moduleClosure graph unreached
      targets = filter ((== Just ".hs") . fileExtension . sourceFilePath) (Set.toAscList (closureFiles graph unreached))
   in if Set.null unreached
        then Nothing
        else
          Just
            ClosureLayout
              { closureLayoutFiles = closureFiles graph closure,
                closureLayoutPluginExceptions = Set.filter (not . isLibraryModule graph) closure,
                closureLayoutTargets = targets
              }

-- | A GHC response file, to be run from the root of the closure's source
-- tree, that compiles the closure's targets with the plugin leaving the
-- right modules alone.
renderGhcArgs :: ClosureLayout -> Text
renderGhcArgs ClosureLayout {..} =
  let exceptionsArg =
        [ T.concat
            [ "-fplugin-opt=Test.Syd.Mutation.Plugin:--exceptions=",
              T.intercalate "," (map moduleNameText (Set.toAscList closureLayoutPluginExceptions))
            ]
        | not (Set.null closureLayoutPluginExceptions)
        ]
      targetArgs = map (T.pack . fromRelFile . sourceFileUnderRoot) closureLayoutTargets
   in T.unlines (map escapeResponseFileArg (exceptionsArg ++ targetArgs))

-- | Escape one argument for a GHC response file, which splits on whitespace
-- and treats quotes and backslashes specially.
escapeResponseFileArg :: Text -> Text
escapeResponseFileArg =
  T.concatMap $ \c ->
    if c `elem` ['\\', '\'', '"'] || c == ' ' || c == '\t' || c == '\n' || c == '\r'
      then T.pack ['\\', c]
      else T.singleton c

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
  for_ perSpecClosuresSettingCompiledFromSource assertNotInPackageSet
  withSystemTempDir "per-spec-closures" $ \workDir -> do
    let sourceRoot = workDir </> sourceRootDir
    let sideRoot side = sourceRoot </> sourceSideDir side
    forM_ perSpecClosuresSettingLibraryDirs $ copyTreeKeepingExisting (sideRoot LibrarySide)
    forM_ perSpecClosuresSettingTestDirs $ copyTreeKeepingExisting (sideRoot TestSide)
    forM_ perSpecClosuresSettingModuleOverrides $ applyModuleOverride sourceRoot
    (_, libraryFiles) <- listDirRecurRel (sideRoot LibrarySide)
    let libraryRoots = mapMaybe moduleNameOfRelFile libraryFiles
    let specs = Set.fromList (map specOutputModule perSpecClosuresSettingSpecs)
    let makefile = "dependencies.mk"
    runProcess_ $
      setWorkingDir (fromAbsDir workDir) $
        proc "ghc" (ghcDependArgs makefile (libraryRoots ++ Set.toAscList specs))
    makefileContents <- SB.readFile (fromAbsDir workDir ++ makefile)
    makefileText <- either (die . show) pure (TE.decodeUtf8' makefileContents)
    graph <- either die pure (parseDependencyMakefile makefileText)
    let testMain = SourceFile TestSide perSpecClosuresSettingTestMain
    testMainExists <- doesFileExist (sourceRoot </> sourceFileUnderRoot testMain)
    unless testMainExists $
      die (unwords ["The test suite's main", fromRelFile perSpecClosuresSettingTestMain, "is in none of the test directories."])
    forM_ perSpecClosuresSettingSpecs $ \SpecOutput {..} ->
      writeClosure sourceRoot specOutputDir (specClosureLayout graph testMain specOutputModule)
    writeClosure sourceRoot perSpecClosuresSettingUnreachedOutDir (unreachedClosureLayout graph specs)
    ensureDir perSpecClosuresSettingGraphOutDir
    LB.writeFile (fromAbsFile (perSpecClosuresSettingGraphOutDir </> [relfile|closures.json|])) (graphJSON graph specs)
    LB.writeFile (fromAbsFile (perSpecClosuresSettingGraphOutDir </> [relfile|unreached.json|])) (unreachedJSON graph specs)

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

-- | Copy every file under a directory into another, leaving alone the files
-- that are already there, so that the first directory to provide a file wins.
copyTreeKeepingExisting :: Path Abs Dir -> Path Abs Dir -> IO ()
copyTreeKeepingExisting dest src = do
  (_, files) <- listDirRecurRel src
  forM_ files $ \f -> do
    exists <- doesFileExist (dest </> f)
    unless exists $ do
      ensureDir (parent (dest </> f))
      copyFile (src </> f) (dest </> f)

applyModuleOverride :: Path Abs Dir -> ModuleOverride -> IO ()
applyModuleOverride sourceRoot ModuleOverride {..} = do
  rel <- either die pure (moduleNameRelFile moduleOverrideModule)
  let candidates = [sourceRoot </> sourceSideDir side </> rel | side <- [LibrarySide, TestSide]]
  existing <- filterM doesFileExist candidates
  case existing of
    target : _ -> copyFile moduleOverrideFile target
    [] -> die (unwords ["There is no module", T.unpack (moduleNameText moduleOverrideModule), "to override."])

-- | Write one closure output: the closure's files under @src@, and the GHC
-- arguments that compile it in @ghc-args@.  An output with nothing to build
-- stays empty.
writeClosure :: Path Abs Dir -> Path Abs Dir -> Maybe ClosureLayout -> IO ()
writeClosure sourceRoot outDir mLayout = do
  ensureDir outDir
  for_ mLayout $ \layout -> do
    forM_ (Set.toList (closureLayoutFiles layout)) $ \f -> do
      let rel = sourceFileUnderRoot f
      let dest = outDir </> sourceRootDir </> rel
      ensureDir (parent dest)
      copyFile (sourceRoot </> rel) dest
    SB.writeFile (fromAbsFile (outDir </> [relfile|ghc-args|])) (TE.encodeUtf8 (renderGhcArgs layout))
