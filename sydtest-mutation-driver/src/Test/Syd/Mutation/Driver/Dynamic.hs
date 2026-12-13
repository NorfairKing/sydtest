{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

-- | A mutation check split into a derivation per test and a derivation per
-- mutation, made at build time with dynamic derivations and @recursive-nix@.
--
-- Which tests a spec has, and which of them cover which mutation, is only
-- known once its executable is built and its tests have run, so the split
-- happens in two producers, each a build whose output is a derivation:
--
-- 1. 'runPlanCoverage' lists each spec's tests and adds a coverage
--    derivation per test, and the second producer, which reads them all.
-- 2. 'runPlanMutations' reads that coverage and adds a derivation per
--    mutation that a test covers, and the aggregate, which reads them all.
--
-- Its verdicts are the ones a run of the driver's @coverage@ and @run@ over
-- each spec's executable gives: each coverage derivation runs one test
-- through the same coverage phase, a mutation's budget and covering tests
-- are worked out from all of them the way that phase does, and each mutation
-- derivation runs one mutation through the same mutation phase.
module Test.Syd.Mutation.Driver.Dynamic
  ( DynamicContext (..),
    SpecExe (..),
    CoveragePlanConfig (..),
    SpecCoverage (..),
    TestCoverage (..),
    MutationPlanConfig (..),
    MutationTask (..),
    AggregateConfig (..),
    Verdict (..),
    VerdictEntry (..),
    runPlanCoverage,
    runPlanMutations,
    runMutateOne,
    runAggregate,
    coverageOfTest,
    GroupStep (..),
    planGroup,
    reportSkipCause,
    outcomeVerdict,
    verdictRank,
    verdictName,
    aggregateVerdicts,
  )
where

import Autodocodec
import Control.Monad (foldM, forM, unless)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)
import Path
import Path.IO (copyFile, ensureDir, withCurrentDir, withSystemTempDir)
import System.Exit (ExitCode (..), die, exitWith)
import Test.Syd.Mutation.AugmentedManifest
  ( AugmentedManifest (..),
    AugmentedMutationGroup (..),
    AugmentedMutationRecord (..),
    ControlFailedMutation (..),
    MutationGroupReport (..),
    MutationOutcome (..),
    MutationRunReport (..),
    RunSoundness (..),
    SkippedMutation (..),
    SurvivedMutation (..),
    TimedOutMutation (..),
    UncoveredMutation (..),
    readAugmentedManifestFile,
    readMutationRunReport,
    runSoundness,
    writeAugmentedManifestFile,
    writeMutationRunReport,
  )
import Test.Syd.Mutation.Driver.Coverage (buildAugmentedManifest, listSuiteTestIds)
import Test.Syd.Mutation.Driver.Dynamic.Derivation
import Test.Syd.Mutation.Driver.Mutate (mutationRunReportOf, runMutationMode)
import Test.Syd.Mutation.Driver.OptParse (SuiteConfig (..), SuitePkgSpec (..), parseSuitePkgSpec)
import Test.Syd.Mutation.Driver.SuitePkg (walkSuitePkgs)
import Test.Syd.Mutation.Manifest (MutationGroup (..), MutationManifest (..), MutationRecord (..), readManifestDir)
import Test.Syd.Mutation.Runtime (MutationId, renderMutationId)
import Test.Syd.Mutation.TestBaselineMap (TestBaselineMap (..), readTestBaselineMapDirIfExists, writeTestBaselineMapDir)
import Test.Syd.Mutation.TestId (TestId, renderTestId)

-- | What every derivation this makes needs, from the Nix expression that
-- starts it.
data DynamicContext = DynamicContext
  { -- | The aggregate's name.  The producer of the aggregate is called this
    -- with @.drv@ appended, and the producer of that one with @.drv.drv@,
    -- because a derivation that a build produces is named after that build.
    dynamicContextName :: !Text,
    dynamicContextSystem :: !Text,
    -- | The driver's executable.
    dynamicContextDriver :: !Text,
    dynamicContextBash :: !Text,
    dynamicContextNix :: !Text,
    -- | The package of the test suites, which is how the driver tells them
    -- apart in its errors.
    dynamicContextTestPackage :: !Text,
    -- | Where the tests run.
    dynamicContextResources :: !Text,
    dynamicContextChildMemLimit :: !Text,
    -- | The environment the tests run in.  Every store path in it is an
    -- input of the derivations that run them.
    dynamicContextEnvironment :: !(Map.Map Text Text),
    -- | The manifests of every library module, which say what every mutation
    -- is: the ones no spec covers are reported as uncovered.
    dynamicContextManifests :: ![Text]
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec DynamicContext)

instance HasCodec DynamicContext where
  codec =
    object "DynamicContext" $
      DynamicContext
        <$> requiredField' "name" .= dynamicContextName
        <*> requiredField' "system" .= dynamicContextSystem
        <*> requiredField' "driver" .= dynamicContextDriver
        <*> requiredField' "bash" .= dynamicContextBash
        <*> requiredField' "nix" .= dynamicContextNix
        <*> requiredField' "test_package" .= dynamicContextTestPackage
        <*> requiredField' "resources" .= dynamicContextResources
        <*> requiredField' "child_mem_limit" .= dynamicContextChildMemLimit
        <*> requiredField' "environment" .= dynamicContextEnvironment
        <*> requiredField' "manifests" .= dynamicContextManifests

-- | One spec's executable, built from the spec's import closure.
data SpecExe = SpecExe
  { specExeModule :: !Text,
    -- | Where the executable is installed, as the driver's @--suite-pkg@
    -- expects.
    specExeDir :: !Text,
    -- | The manifest of the library modules it instrumented.
    specExeManifest :: !Text
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec SpecExe)

instance HasCodec SpecExe where
  codec =
    object "SpecExe" $
      SpecExe
        <$> requiredField' "module" .= specExeModule
        <*> requiredField' "exe" .= specExeDir
        <*> requiredField' "manifest" .= specExeManifest

data CoveragePlanConfig = CoveragePlanConfig
  { coveragePlanConfigContext :: !DynamicContext,
    coveragePlanConfigSpecs :: ![SpecExe]
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec CoveragePlanConfig)

instance HasCodec CoveragePlanConfig where
  codec =
    object "CoveragePlanConfig" $
      CoveragePlanConfig
        <$> requiredField' "context" .= coveragePlanConfigContext
        <*> requiredField' "specs" .= coveragePlanConfigSpecs

-- | One spec's tests, each with where its coverage is.
data SpecCoverage = SpecCoverage
  { specCoverageExe :: !SpecExe,
    specCoverageSuite :: !Text,
    specCoverageTests :: ![TestCoverage]
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec SpecCoverage)

instance HasCodec SpecCoverage where
  codec =
    object "SpecCoverage" $
      SpecCoverage
        <$> requiredField' "exe" .= specCoverageExe
        <*> requiredField' "suite" .= specCoverageSuite
        <*> requiredField' "tests" .= specCoverageTests

data TestCoverage = TestCoverage
  { testCoverageTest :: !TestId,
    -- | The output of the test's coverage derivation, by its placeholder
    -- until Nix builds the derivation that reads it.
    testCoverageDir :: !Text
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec TestCoverage)

instance HasCodec TestCoverage where
  codec =
    object "TestCoverage" $
      TestCoverage
        <$> requiredField' "test" .= testCoverageTest
        <*> requiredField' "coverage" .= testCoverageDir

data MutationPlanConfig = MutationPlanConfig
  { mutationPlanConfigContext :: !DynamicContext,
    mutationPlanConfigSpecs :: ![SpecCoverage]
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec MutationPlanConfig)

instance HasCodec MutationPlanConfig where
  codec =
    object "MutationPlanConfig" $
      MutationPlanConfig
        <$> requiredField' "context" .= mutationPlanConfigContext
        <*> requiredField' "specs" .= mutationPlanConfigSpecs

-- | One mutation to run, as the coverage phase would have handed it to the
-- mutation phase.
data MutationTask = MutationTask
  { mutationTaskRecord :: !AugmentedMutationRecord,
    -- | What each of its covering tests cost on its own.
    mutationTaskBaselines :: !TestBaselineMap
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec MutationTask)

instance HasCodec MutationTask where
  codec =
    object "MutationTask" $
      MutationTask
        <$> requiredField' "record" .= mutationTaskRecord
        <*> requiredField' "baselines" .= mutationTaskBaselines

data AggregateConfig = AggregateConfig
  { aggregateConfigManifests :: ![Text],
    -- | The outputs of the mutation derivations, each holding a report.
    aggregateConfigReports :: ![Text],
    -- | The verdicts that were known without running anything.
    aggregateConfigDecided :: ![VerdictEntry]
  }
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec AggregateConfig)

instance HasCodec AggregateConfig where
  codec =
    object "AggregateConfig" $
      AggregateConfig
        <$> requiredField' "manifests" .= aggregateConfigManifests
        <*> requiredField' "reports" .= aggregateConfigReports
        <*> requiredField' "decided" .= aggregateConfigDecided

-- | What became of a mutation, without the details a report gives.
data Verdict
  = VerdictKilled
  | VerdictControlFailed
  | VerdictTimedOut
  | VerdictSurvived
  | VerdictControlPassed
  | VerdictSkipped
  | VerdictUncovered
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance HasCodec Verdict where
  codec =
    stringConstCodec $
      (VerdictKilled, verdictName VerdictKilled)
        :| [(v, verdictName v) | v <- [succ VerdictKilled .. maxBound]]

-- | What a report calls an outcome with this verdict.
verdictName :: Verdict -> Text
verdictName = \case
  VerdictKilled -> "killed"
  VerdictControlFailed -> "control_failed"
  VerdictTimedOut -> "timed_out"
  VerdictSurvived -> "survived"
  VerdictControlPassed -> "control_passed"
  VerdictSkipped -> "skipped"
  VerdictUncovered -> "uncovered"

data VerdictEntry = VerdictEntry
  { verdictEntryId :: !MutationId,
    verdictEntryVerdict :: !Verdict
  }
  deriving (Show, Eq, Generic)

instance HasCodec VerdictEntry where
  codec =
    object "VerdictEntry" $
      VerdictEntry
        <$> requiredField' "id" .= verdictEntryId
        <*> requiredField' "verdict" .= verdictEntryVerdict

-- | The first producer: add a coverage derivation for every test of every
-- spec, and the second producer, and write the second producer's
-- derivation to the output.
runPlanCoverage :: Path Abs File -> Path Abs File -> IO ()
runPlanCoverage configFile outFile = do
  CoveragePlanConfig {..} <- readConfig configFile
  let context = coveragePlanConfigContext
  planned <- fmap concat (mapM (planSpecCoverage context) coveragePlanConfigSpecs)
  let specCoverages = map fst planned
  let coverageDrvs = Set.fromList (concatMap snd planned)
  planner <-
    addDerivation
      (T.unpack (dynamicContextNix context))
      (mutationPlannerDerivation context specCoverages coverageDrvs)
  copyStorePathTo planner outFile

-- | Add a coverage derivation for each test of one spec.
--
-- A spec without mutations to cover needs no coverage: every mutation it
-- could reach is in another spec's manifest or the unreached one.
planSpecCoverage :: DynamicContext -> SpecExe -> IO [(SpecCoverage, [StorePath])]
planSpecCoverage context spec = do
  manifestDir <- parseAbsDir (T.unpack (specExeManifest spec))
  MutationManifest groups <- readManifestDir manifestDir
  if all (\(MutationGroup records) -> null records) groups
    then pure []
    else do
      suitePkg <- either die pure (parseSuitePkgSpec (T.unpack (suitePkgArg context spec)))
      suites <- walkSuitePkgs [suitePkg]
      (suite, suiteConfig) <- case Map.toList suites of
        [only] -> pure only
        _ -> die (unwords ["Expected one test suite for", T.unpack (specExeModule spec), "but found", show (Map.keys suites)])
      tests <-
        withCurrentDir (suitePkgSpecResourceDir suitePkg) $
          listSuiteTestIds (suiteConfigExe suiteConfig)
      planned <- forM tests $ \test -> do
        drv <-
          addDerivation
            (T.unpack (dynamicContextNix context))
            (coverageDerivation context spec test)
        pure
          ( TestCoverage
              { testCoverageTest = test,
                testCoverageDir = caOutputPlaceholder drv "out"
              },
            drv
          )
      pure
        [ ( SpecCoverage
              { specCoverageExe = spec,
                specCoverageSuite = suite,
                specCoverageTests = map fst planned
              },
            map snd planned
          )
        ]

-- | One test's coverage, by the driver's coverage phase run on that test
-- alone.
coverageDerivation :: DynamicContext -> SpecExe -> TestId -> Derivation
coverageDerivation context spec test =
  Derivation
    { derivationName =
        sanitiseDerivationName
          (T.pack (concat [T.unpack (dynamicContextName context), "-coverage-", T.unpack (specExeModule spec), "-", T.unpack (shortHash (renderTestId test))])),
      derivationSystem = dynamicContextSystem context,
      derivationBuilder = dynamicContextDriver context,
      derivationArgs =
        [ "coverage",
          "--manifest",
          specExeManifest spec,
          "--suite-pkg",
          suitePkgArg context spec,
          "--test",
          renderTestId test,
          "--mutation-augmented-manifest-dir",
          T.pack (concat [T.unpack (outputPlaceholder "out"), "/augmented"])
        ],
      derivationEnv = dynamicContextEnvironment context,
      derivationInputDrvs = Set.empty,
      derivationInputSrcs = testRunInputs context spec,
      derivationOutputMethod = OutputNar
    }

-- | The second producer, which reads every test's coverage.
mutationPlannerDerivation :: DynamicContext -> [SpecCoverage] -> Set StorePath -> Derivation
mutationPlannerDerivation context specCoverages coverageDrvs =
  let config =
        MutationPlanConfig
          { mutationPlanConfigContext = context,
            mutationPlanConfigSpecs = specCoverages
          }
   in Derivation
        { derivationName = T.pack (concat [T.unpack (dynamicContextName context), ".drv"]),
          derivationSystem = dynamicContextSystem context,
          derivationBuilder = dynamicContextBash context,
          derivationArgs = withConfigFile (dynamicContextDriver context) ["plan-mutations", "--out", outputPlaceholder "out"],
          derivationEnv =
            Map.fromList
              [ ("config", jsonText config),
                ("passAsFile", "config"),
                ("requiredSystemFeatures", "recursive-nix")
              ],
          derivationInputDrvs = coverageDrvs,
          derivationInputSrcs =
            Set.unions
              [ toolInputs context,
                manifestInputs context,
                Set.unions (map (testRunInputs context . specCoverageExe) specCoverages)
              ],
          derivationOutputMethod = OutputText
        }

-- | The second producer: add a derivation for every mutation that a test
-- covers, and the aggregate, and write the aggregate's derivation to the
-- output.
runPlanMutations :: Path Abs File -> Path Abs File -> IO ()
runPlanMutations configFile outFile = do
  MutationPlanConfig {..} <- readConfig configFile
  let context = mutationPlanConfigContext
  planned <- mapM (planSpecMutations context) mutationPlanConfigSpecs
  let decided = concatMap fst planned
  let mutationDrvs = concatMap snd planned
  aggregate <-
    addDerivation
      (T.unpack (dynamicContextNix context))
      (aggregateDerivation context decided mutationDrvs)
  copyStorePathTo aggregate outFile

-- | Work out one spec's mutations from its tests' coverage, the way the
-- coverage phase does for a whole suite, and add a derivation for each one
-- that has to run.
planSpecMutations :: DynamicContext -> SpecCoverage -> IO ([VerdictEntry], [StorePath])
planSpecMutations context SpecCoverage {..} = do
  manifestDir <- parseAbsDir (T.unpack (specExeManifest specCoverageExe))
  manifest <- readManifestDir manifestDir
  perTest <- forM specCoverageTests $ \TestCoverage {..} -> do
    dir <- parseAbsDir (T.unpack testCoverageDir)
    let augmentedDir = dir </> [reldir|augmented|]
    augmented <- readAugmentedManifestFile augmentedDir
    baselines <- fromMaybe mempty <$> readTestBaselineMapDirIfExists augmentedDir
    pure (coverageOfTest specCoverageSuite testCoverageTest augmented, baselines)
  let coverage = Map.unionsWith Set.union (map fst perTest)
  let TestBaselineMap baselines = mconcat (map snd perTest)
  let AugmentedManifest groups = buildAugmentedManifest specCoverageSuite coverage baselines manifest
  planned <- forM groups $ \(AugmentedMutationGroup records) ->
    foldM (addStep baselines) ([], [], Nothing) (planGroup records)
  pure (concat [d | (d, _, _) <- planned], concat [drvs | (_, drvs, _) <- planned])
  where
    addStep ::
      Map.Map TestId Word ->
      ([VerdictEntry], [StorePath], Maybe StorePath) ->
      GroupStep ->
      IO ([VerdictEntry], [StorePath], Maybe StorePath)
    addStep baselines (decided, drvs, previous) = \case
      StepDecided entry -> pure (entry : decided, drvs, previous)
      StepRun record -> do
        let covering = Set.fromList (concat (Map.elems (augmentedMutationRecordCoveringTests record)))
        let task =
              MutationTask
                { mutationTaskRecord = record,
                  mutationTaskBaselines = TestBaselineMap (Map.restrictKeys baselines covering)
                }
        drv <-
          addDerivation
            (T.unpack (dynamicContextNix context))
            (mutationDerivation context specCoverageExe task previous)
        pure (decided, drv : drvs, Just drv)

-- | Which of a spec's mutations one test covers, from the augmented manifest
-- of a coverage run of that test alone.
--
-- Such a run lists the test as covering every mutation it reached, controls
-- included, because a control keeps a sample of its covering tests and a
-- sample of one test is that test.
coverageOfTest :: Text -> TestId -> AugmentedManifest -> Map.Map MutationId (Set TestId)
coverageOfTest suite test (AugmentedManifest groups) =
  Map.fromList
    [ (augmentedMutationRecordId record, Set.singleton test)
    | AugmentedMutationGroup records <- groups,
      record <- records,
      test `elem` Map.findWithDefault [] suite (augmentedMutationRecordCoveringTests record)
    ]

-- | What to do about one mutation of a group.
data GroupStep
  = -- | Its verdict is known without running anything.
    StepDecided !VerdictEntry
  | -- | Run it, after the mutation of the previous step to run, if any.
    StepRun !AugmentedMutationRecord
  deriving (Show, Eq, Generic)

-- | What to do about each mutation of a group, in order.
--
-- The mutation phase runs a group's mutations in order and skips the rest
-- of the group after a mutation that survives or that no test covers.
-- So once one of them runs, whether the next one runs depends on how that
-- one went, and its derivation reads the previous one's report.
-- Before any runs, it only depends on whether the first one is covered.
planGroup :: [AugmentedMutationRecord] -> [GroupStep]
planGroup = \case
  [] -> []
  records@(first : rest)
    | isCovered first -> map StepRun records
    | otherwise ->
        let firstId = augmentedMutationRecordId first
         in StepDecided (VerdictEntry firstId VerdictUncovered)
              : [StepDecided (VerdictEntry (augmentedMutationRecordId r) VerdictSkipped) | r <- rest]
  where
    isCovered :: AugmentedMutationRecord -> Bool
    isCovered = not . all null . Map.elems . augmentedMutationRecordCoveringTests

-- | One mutation, run by the driver's mutation phase, unless the one before
-- it in its group says to skip it.
mutationDerivation :: DynamicContext -> SpecExe -> MutationTask -> Maybe StorePath -> Derivation
mutationDerivation context spec task previous =
  Derivation
    { derivationName =
        sanitiseDerivationName
          (T.pack (concat [T.unpack (dynamicContextName context), "-mutation-", renderMutationId (augmentedMutationRecordId (mutationTaskRecord task))])),
      derivationSystem = dynamicContextSystem context,
      derivationBuilder = dynamicContextBash context,
      derivationArgs =
        withTaskFile
          (dynamicContextDriver context)
          ( concat
              [ [ "mutate-one",
                  "--suite-pkg",
                  suitePkgArg context spec,
                  "--child-mem-limit",
                  dynamicContextChildMemLimit context,
                  "--out-dir",
                  outputPlaceholder "out"
                ],
                concat [["--after", caOutputPlaceholder p "out"] | p <- maybeToList previous]
              ]
          ),
      derivationEnv =
        Map.union
          (Map.fromList [("task", jsonText task), ("passAsFile", "task")])
          (dynamicContextEnvironment context),
      derivationInputDrvs = Set.fromList (maybeToList previous),
      derivationInputSrcs = testRunInputs context spec,
      derivationOutputMethod = OutputNar
    }

-- | The aggregate of every mutation derivation's report.
aggregateDerivation :: DynamicContext -> [VerdictEntry] -> [StorePath] -> Derivation
aggregateDerivation context decided mutationDrvs =
  let config =
        AggregateConfig
          { aggregateConfigManifests = dynamicContextManifests context,
            aggregateConfigReports = [caOutputPlaceholder drv "out" | drv <- mutationDrvs],
            aggregateConfigDecided = decided
          }
   in Derivation
        { derivationName = dynamicContextName context,
          derivationSystem = dynamicContextSystem context,
          derivationBuilder = dynamicContextBash context,
          derivationArgs = withConfigFile (dynamicContextDriver context) ["aggregate", "--out-dir", outputPlaceholder "out"],
          derivationEnv = Map.fromList [("config", jsonText config), ("passAsFile", "config")],
          derivationInputDrvs = Set.fromList mutationDrvs,
          derivationInputSrcs =
            Set.union
              (toolInputs context)
              (manifestInputs context),
          derivationOutputMethod = OutputNar
        }

-- | Arguments for bash to run the driver with, followed by @--config@ and the
-- file Nix writes the @config@ attribute to.
--
-- The configuration goes through a file because it can be longer than the
-- kernel lets a single argument or environment variable be.
withConfigFile :: Text -> [Text] -> [Text]
withConfigFile driver args = "-c" : "exec \"$0\" \"$@\" --config \"$configPath\"" : driver : args

-- | Like 'withConfigFile', for the @task@ attribute.
withTaskFile :: Text -> [Text] -> [Text]
withTaskFile driver args = "-c" : "exec \"$0\" \"$@\" --task \"$taskPath\"" : driver : args

suitePkgArg :: DynamicContext -> SpecExe -> Text
suitePkgArg context spec =
  T.intercalate "=" [dynamicContextTestPackage context, specExeDir spec, dynamicContextResources context]

-- | What a derivation that runs a spec's tests reads.
testRunInputs :: DynamicContext -> SpecExe -> Set StorePath
testRunInputs context spec =
  Set.unions
    ( toolInputs context
        : map
          storePathsIn
          ( [specExeDir spec, specExeManifest spec, dynamicContextResources context]
              ++ Map.elems (dynamicContextEnvironment context)
          )
    )

toolInputs :: DynamicContext -> Set StorePath
toolInputs context =
  Set.unions
    (map storePathsIn [dynamicContextDriver context, dynamicContextBash context, dynamicContextNix context])

manifestInputs :: DynamicContext -> Set StorePath
manifestInputs context = Set.unions (map storePathsIn (dynamicContextManifests context))

-- | Run one mutation, as the driver's mutation phase runs one mutation of a
-- group, and write a report of it to the output directory.
--
-- When the mutation before it in its group survived, was not covered, or
-- was skipped, it is skipped for the same reason.
runMutateOne ::
  -- | The 'MutationTask'.
  Path Abs File ->
  SuitePkgSpec ->
  Maybe String ->
  -- | The output of the mutation before this one in its group, if any.
  Maybe (Path Abs Dir) ->
  Path Abs Dir ->
  IO ()
runMutateOne taskFile suitePkg childMemLimit mAfter outDir = do
  MutationTask {..} <- readConfig taskFile
  mCause <- case mAfter of
    Nothing -> pure Nothing
    Just after -> reportSkipCause <$> readMutationRunReport after
  case mCause of
    Just cause -> do
      ensureDir outDir
      writeMutationRunReport
        outDir
        ( mutationRunReportOf
            [MutationGroupReport [OutcomeSkipped (SkippedMutation mutationTaskRecord cause)]]
        )
    Nothing -> do
      suites <- walkSuitePkgs [suitePkg]
      report <- withSystemTempDir "mutate-one" $ \augmentedDir -> do
        writeAugmentedManifestFile augmentedDir (AugmentedManifest [AugmentedMutationGroup [mutationTaskRecord]])
        writeTestBaselineMapDir augmentedDir mutationTaskBaselines
        runMutationMode False False augmentedDir outDir childMemLimit Nothing suites
      -- A failed control fails the build, as it fails the driver's run.
      case runSoundness report of
        RunUnsound -> exitWith (ExitFailure 1)
        RunSound -> pure ()

-- | Why the mutation after the last one of a report is skipped, if it is:
-- the mutation phase skips the rest of a group after one survives or is not
-- covered, and gives every skipped mutation the same cause.
reportSkipCause :: MutationRunReport -> Maybe MutationId
reportSkipCause report =
  case reverse [o | MutationGroupReport os <- mutationRunReportGroups report, o <- os] of
    [] -> Nothing
    lastOutcome : _ -> case lastOutcome of
      OutcomeSurvived sm -> Just (augmentedMutationRecordId (survivedMutationRecord sm))
      OutcomeUncovered um -> Just (augmentedMutationRecordId (uncoveredMutationRecord um))
      OutcomeSkipped sk -> Just (skippedMutationCause sk)
      OutcomeKilled _ -> Nothing
      OutcomeTimedOut _ -> Nothing
      OutcomeControlPassed _ -> Nothing
      OutcomeControlFailed _ -> Nothing

-- | Write each mutation's verdict, from every report, to @outcomes.json@,
-- and how many mutations got each verdict to @tallies.json@.
runAggregate :: Path Abs File -> Path Abs Dir -> IO ()
runAggregate configFile outDir = do
  AggregateConfig {..} <- readConfig configFile
  manifests <- forM aggregateConfigManifests $ \dir ->
    parseAbsDir (T.unpack dir) >>= readManifestDir
  let allIds = [mutRecId r | MutationManifest groups <- manifests, MutationGroup rs <- groups, r <- rs]
  reports <- forM aggregateConfigReports $ \dir ->
    parseAbsDir (T.unpack dir) >>= readMutationRunReport
  let reported =
        [ VerdictEntry (outcomeId o) (outcomeVerdict o)
        | report <- reports,
          MutationGroupReport os <- mutationRunReportGroups report,
          o <- os
        ]
  let verdicts = aggregateVerdicts allIds (reported ++ aggregateConfigDecided)
  let outcomes = Map.fromList [(T.pack (renderMutationId mid), verdictName v) | (mid, v) <- Map.toList verdicts]
  let tallies = Map.fromListWith (+) [(verdictName v, 1 :: Int) | v <- Map.elems verdicts]
  ensureDir outDir
  LB.writeFile (fromAbsFile (outDir </> [relfile|outcomes.json|])) (Aeson.encode outcomes)
  LB.writeFile (fromAbsFile (outDir </> [relfile|tallies.json|])) (Aeson.encode tallies)
  LB.putStr (Aeson.encode tallies)
  unless (Map.size verdicts == Set.size (Set.fromList allIds)) $
    die "aggregate: lost a mutation"

-- | One verdict for every mutation: of every verdict a spec gave it, the one
-- that says the most about the tests, and 'VerdictUncovered' if no spec
-- gave it one.
--
-- A failed control comes first, because it makes the verdicts of the spec
-- that gave it unsound; but a failed control fails the derivation that
-- found it, so it never gets here.
aggregateVerdicts :: [MutationId] -> [VerdictEntry] -> Map.Map MutationId Verdict
aggregateVerdicts allIds entries =
  let best :: Map.Map MutationId Verdict
      best =
        Map.fromListWith
          (\new old -> if verdictRank new < verdictRank old then new else old)
          [(verdictEntryId e, verdictEntryVerdict e) | e <- entries]
   in Map.fromList [(mid, Map.findWithDefault VerdictUncovered mid best) | mid <- allIds]

-- | How much a verdict says about the tests: lower says more.
verdictRank :: Verdict -> Int
verdictRank = \case
  VerdictKilled -> 0
  VerdictControlFailed -> 0
  VerdictTimedOut -> 1
  VerdictSurvived -> 2
  VerdictControlPassed -> 3
  VerdictSkipped -> 4
  VerdictUncovered -> 5

outcomeVerdict :: MutationOutcome -> Verdict
outcomeVerdict = \case
  OutcomeKilled _ -> VerdictKilled
  OutcomeSurvived _ -> VerdictSurvived
  OutcomeTimedOut _ -> VerdictTimedOut
  OutcomeUncovered _ -> VerdictUncovered
  OutcomeSkipped _ -> VerdictSkipped
  OutcomeControlPassed _ -> VerdictControlPassed
  OutcomeControlFailed _ -> VerdictControlFailed

outcomeId :: MutationOutcome -> MutationId
outcomeId =
  augmentedMutationRecordId . \case
    OutcomeKilled r -> r
    OutcomeSurvived sm -> survivedMutationRecord sm
    OutcomeTimedOut tm -> timedOutMutationRecord tm
    OutcomeUncovered um -> uncoveredMutationRecord um
    OutcomeSkipped sk -> skippedMutationRecord sk
    OutcomeControlPassed r -> r
    OutcomeControlFailed cf -> controlFailedMutationRecord cf

readConfig :: (HasCodec a) => Path Abs File -> IO a
readConfig file = do
  contents <- LB.readFile (fromAbsFile file)
  case eitherDecodeJSONViaCodec contents of
    Left err -> die (unwords ["Could not read", fromAbsFile file, ":", err])
    Right a -> pure a

jsonText :: (HasCodec a) => a -> Text
jsonText = TE.decodeUtf8 . LB.toStrict . encodeJSONViaCodec

copyStorePathTo :: StorePath -> Path Abs File -> IO ()
copyStorePathTo storePath out = do
  from <- parseAbsFile (storePathFile storePath)
  copyFile from out
