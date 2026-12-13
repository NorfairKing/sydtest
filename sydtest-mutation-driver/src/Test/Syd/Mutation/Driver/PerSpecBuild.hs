{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

-- | The @per-spec-build@ subcommand: compile one closure that
-- @per-spec-closures@ wrote, with the library's modules instrumented, and
-- link the test suite if it has one.
--
-- Each package's units are compiled by one GHC run in that package's
-- directory, because that is where Cabal runs GHC when it builds the
-- package: Template Haskell that reads a file by a relative path, and
-- sydtest-discover, which finds the specs relative to it, expect to run
-- there.
-- The library's units are compiled first, and the test package's units see
-- them through a package database, as they would see the installed library.
module Test.Syd.Mutation.Driver.PerSpecBuild
  ( runPerSpecBuild,
    unitArgs,
    packageDatabaseEntry,
    linkArgs,
    renderResponseFile,
    escapeResponseFileArg,
  )
where

import Control.Monad (forM, unless)
import Data.Foldable (for_)
import Data.List (isSuffixOf, partition, sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Path
import Path.IO (ensureDir, listDirRecurRel, withSystemTempDir)
import System.Environment (getEnvironment)
import System.Exit (die)
import System.Process.Typed (proc, runProcess_, setEnv, setWorkingDir)
import Test.Syd.Mutation.Driver.ModuleGraph (SourceSide (..), sourceRootDir, sourceSideDir)
import Test.Syd.Mutation.Driver.OptParse (PerSpecBuildSettings (..))
import Test.Syd.Mutation.Driver.PerSpecPlan

runPerSpecBuild :: PerSpecBuildSettings -> IO ()
runPerSpecBuild PerSpecBuildSettings {..} = do
  ensureDir perSpecBuildSettingManifestDir
  for_ perSpecBuildSettingOutDir ensureDir
  readClosurePlan perSpecBuildSettingClosure >>= \case
    ClosureNothingToBuild _ -> pure ()
    ClosureBuild BuildPlan {..} ->
      withSystemTempDir "per-spec-build" $ \workDir -> do
        -- Compiled where it is rather than from a copy, so that no path of
        -- this build, which differs from one build to the next, can end up
        -- in what it builds.
        let sourceRoot = perSpecBuildSettingClosure </> sourceRootDir
        let buildDir = workDir </> [reldir|build|]
        let databaseDir = workDir </> [reldir|package-db|]
        let unitsDir = workDir </> [reldir|units|]
        ensureDir unitsDir
        ensureDir databaseDir
        environment <- getEnvironment
        let manifestVar = "MUTATION_PLUGIN_MANIFEST_DIR"
        let compile side units =
              unless (null units) $ do
                unitFiles <- forM units $ \unit -> do
                  file <- (unitsDir </>) <$> parseRelFile (T.unpack (unitPlanId unit))
                  T.writeFile (fromAbsFile file) (renderResponseFile (unitArgs buildDir databaseDir perSpecBuildSettingPluginConfig unit))
                  pure file
                runProcess_ $
                  setWorkingDir (fromAbsDir (sourceRoot </> sourceSideDir side)) $
                    setEnv ((manifestVar, fromAbsDir perSpecBuildSettingManifestDir) : filter ((/= manifestVar) . fst) environment) $
                      proc "ghc" (["--make", "-no-link"] ++ commonArgs ++ concat [["-unit", '@' : fromAbsFile f] | f <- unitFiles])
        let (libraryUnits, testUnits) = partition ((== LibrarySide) . unitPlanSide) buildPlanUnits
        compile LibrarySide libraryUnits
        for_ libraryUnits $ \unit -> do
          file <- (databaseDir </>) <$> parseRelFile (T.unpack (unitPlanId unit) ++ ".conf")
          T.writeFile (fromAbsFile file) (packageDatabaseEntry buildDir unit)
        runProcess_ $ proc "ghc-pkg" ["--package-db", fromAbsDir databaseDir, "recache"]
        compile TestSide testUnits
        for_ buildPlanExecutable $ \executable -> do
          outDir <- maybe (die "The closure has a test suite to link, so per-spec-build needs --out-dir.") pure perSpecBuildSettingOutDir
          (_, files) <- listDirRecurRel buildDir
          exe <- (outDir </>) . ([reldir|test|] </>) <$> parseRelFile (T.unpack (executablePlanName executable))
          ensureDir (parent exe)
          -- GHC writes the objects it links into the executable, so they are
          -- named relative to the build directory: an absolute name would
          -- hold this build's temporary directory, and the executable would
          -- differ from one build to the next.
          runProcess_ $
            setWorkingDir (fromAbsDir buildDir) $
              proc "ghc" (map T.unpack (linkArgs executable) ++ commonArgs ++ ["-o", fromAbsFile exe] ++ sort (filter (".o" `isSuffixOf`) (map fromRelFile files)))

-- | Arguments that every compile and link of a closure shares.
--
-- Everything is compiled and linked dynamically, because that measured
-- faster than statically: the link is shorter, and a module that runs
-- Template Haskell is compiled once rather than also a second time for the
-- dynamically linked compiler to load.
-- A dynamic compile reads the interfaces of a package from a database as
-- @.dyn_hi@ files, so that is what the library's unit has to write for the
-- test package's units to find it.
commonArgs :: [String]
commonArgs = ["-dynamic", "-hisuf", "dyn_hi"]

-- | The arguments of one home unit, to be run from its package's directory.
unitArgs :: Path Abs Dir -> Path Abs Dir -> Maybe (Path Abs File) -> UnitPlan -> [Text]
unitArgs buildDir databaseDir pluginConfig unit@UnitPlan {..} =
  concat
    [ [ "-this-unit-id",
        unitPlanId,
        "-outputdir",
        T.pack (fromAbsDir (unitBuildDir buildDir unit)),
        "-package-db",
        T.pack (fromAbsDir databaseDir)
      ],
      concatMap (\d -> ["-package-id", d]) unitPlanDependsOn,
      unitPlanFlags,
      case unitPlanInstrumentation of
        NotInstrumented -> []
        Instrumented ->
          [ "-fplugin=Test.Syd.Mutation.Plugin",
            "-plugin-package=sydtest-mutation-plugin",
            "-package=sydtest-mutation-plugin"
          ]
            ++ [T.pack ("-fplugin-opt=Test.Syd.Mutation.Plugin:--config-file=" ++ fromAbsFile f) | f <- maybe [] pure pluginConfig],
      -- As the unsplit check compiles the library it instruments.
      ["-O0"],
      unitPlanTargets
    ]

unitBuildDir :: Path Abs Dir -> UnitPlan -> Path Abs Dir
unitBuildDir buildDir unit =
  -- A unit id is a single path component, so this only fails on a plan that
  -- per-spec-closures did not write.
  maybe buildDir (buildDir </>) (parseRelDir (T.unpack (unitPlanId unit)))

-- | A compiled unit as a package database entry, so that a unit of the other
-- package can depend on it.
-- It has no library to link: the suite is linked from the objects directly.
packageDatabaseEntry :: Path Abs Dir -> UnitPlan -> Text
packageDatabaseEntry buildDir unit@UnitPlan {..} =
  T.unlines
    [ "name: " <> unitPlanId,
      "version: 0",
      "id: " <> unitPlanId,
      "key: " <> unitPlanId,
      "exposed: True",
      "exposed-modules: " <> T.unwords unitPlanTargets,
      "import-dirs: " <> T.pack (fromAbsDir (unitBuildDir buildDir unit))
    ]

-- | The arguments that link a suite from its units' objects.
-- The instrumented modules call the mutation runtime, which no component
-- depends on itself.
linkArgs :: ExecutablePlan -> [Text]
linkArgs ExecutablePlan {..} =
  executablePlanLinkFlags ++ ["-package", "sydtest-mutation-runtime"]

-- | A GHC response file, one argument per line.
renderResponseFile :: [Text] -> Text
renderResponseFile = T.unlines . map escapeResponseFileArg

-- | Escape one argument for a GHC response file, which splits on whitespace
-- and treats quotes and backslashes specially.
escapeResponseFileArg :: Text -> Text
escapeResponseFileArg =
  T.concatMap $ \c ->
    if c `elem` ['\\', '\'', '"'] || c == ' ' || c == '\t' || c == '\n' || c == '\r'
      then T.pack ['\\', c]
      else T.singleton c
