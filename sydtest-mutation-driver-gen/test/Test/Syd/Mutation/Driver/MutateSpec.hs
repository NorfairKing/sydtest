{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.MutateSpec (spec) where

import qualified Control.Exception as Exception
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Path (fromAbsFile, fromRelFile, parseAbsDir, relfile, (</>))
import Path.IO (canonicalizePath, doesFileExist, getPermissions, listDirRel, setOwnerExecutable, setPermissions, withSystemTempDir)
import System.Exit (ExitCode (..))
import System.Process.Typed (proc, setStdout, useHandleOpen)
import System.Timeout (timeout)
import Test.Syd
import Test.Syd.Mutation.AugmentedManifest
  ( AugmentedManifest (..),
    AugmentedMutationGroup (..),
    AugmentedMutationRecord (..),
    ControlFailedMutation (..),
    ControlTally (..),
    MutationOutcome (..),
    MutationRunReport (..),
    MutationTally (..),
    mutationGroupReportOutcomes,
    readAugmentedManifestFile,
    writeAugmentedManifestFile,
  )
import Test.Syd.Mutation.Driver.Mutate (UnknownCoveringSuite (..), raceChildren, raceOffsets, raceThresholdMicros, runMutationMode, scheduleGroups, writeChildTask)
import Test.Syd.Mutation.Driver.OptParse (SuiteConfig (..), defaultConcurrentChildren)
import Test.Syd.Mutation.Manifest (controlOperatorName)
import Test.Syd.Mutation.Runtime (MutationId (..))
import Test.Syd.Mutation.TestBaselineMap (TestBaselineMap (..), readTestBaselineMapDirIfExists)
import Test.Syd.Mutation.TestId (TestId (..))

spec :: Spec
spec = do
  describe "scheduleGroups" $ do
    it "hands over the most expensive group first" $ do
      -- Every group waits for a slot, so this order is the order they get one,
      -- and the expensive ones have to be under way before the run has only
      -- idle slots left to offer them.  The index each group is reported under
      -- travels with it.
      let cheapTest = TestId (("cheap", 0) :| [])
      let dearTest = TestId (("dear", 0) :| [])
      let recordCoveredBy t =
            AugmentedMutationRecord
              { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                augmentedMutationRecordOperator = "Op",
                augmentedMutationRecordOriginal = "+",
                augmentedMutationRecordReplacement = "-",
                augmentedMutationRecordModule = "M",
                augmentedMutationRecordLine = 1,
                augmentedMutationRecordEndLine = 1,
                augmentedMutationRecordColStart = 1,
                augmentedMutationRecordColEnd = 2,
                augmentedMutationRecordSourceFile = Nothing,
                augmentedMutationRecordSourceLines = [],
                augmentedMutationRecordMutatedLines = [],
                augmentedMutationRecordContextBefore = [],
                augmentedMutationRecordContextAfter = [],
                augmentedMutationRecordCoveringTests = Map.singleton "suite" [t],
                augmentedMutationRecordTimeoutMicros = 30000000,
                augmentedMutationRecordBinding = Nothing,
                augmentedMutationRecordMitigation = Nothing
              }
      let cheapGroup = AugmentedMutationGroup [recordCoveredBy cheapTest]
      let dearGroup = AugmentedMutationGroup [recordCoveredBy dearTest]
      let baselines = TestBaselineMap (Map.fromList [(cheapTest, 1), (dearTest, 1000)])
      scheduleGroups (Just baselines) [(0, cheapGroup), (1, dearGroup)]
        `shouldBe` [(1, dearGroup), (0, cheapGroup)]

    it "leaves the groups in the order they came in when there are no baselines" $ do
      -- Nothing to tell the groups apart by, and the order the manifest gives
      -- is the order a reader of the progress output expects.
      let record =
            AugmentedMutationRecord
              { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                augmentedMutationRecordOperator = "Op",
                augmentedMutationRecordOriginal = "+",
                augmentedMutationRecordReplacement = "-",
                augmentedMutationRecordModule = "M",
                augmentedMutationRecordLine = 1,
                augmentedMutationRecordEndLine = 1,
                augmentedMutationRecordColStart = 1,
                augmentedMutationRecordColEnd = 2,
                augmentedMutationRecordSourceFile = Nothing,
                augmentedMutationRecordSourceLines = [],
                augmentedMutationRecordMutatedLines = [],
                augmentedMutationRecordContextBefore = [],
                augmentedMutationRecordContextAfter = [],
                augmentedMutationRecordCoveringTests =
                  Map.singleton "suite" [TestId (("t", 0) :| [])],
                augmentedMutationRecordTimeoutMicros = 30000000,
                augmentedMutationRecordBinding = Nothing,
                augmentedMutationRecordMitigation = Nothing
              }
      let groups = [(0, AugmentedMutationGroup [record]), (1, AugmentedMutationGroup [record])]
      scheduleGroups Nothing groups `shouldBe` groups

  describe "writeChildTask" $ do
    it "writes the mutation it is given and the baselines of that suite's covering tests" $
      -- The baselines of another suite's covering tests are left out because
      -- the child cannot use them: it orders a forest filtered to its own
      -- suite's covering tests, which no other test id can match.
      withSystemTempDir "child-task" $ \dir -> do
        let coveringTest = TestId (("covering", 0) :| [])
        let elsewhereTest = TestId (("elsewhere", 0) :| [])
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                  augmentedMutationRecordOperator = "Op",
                  augmentedMutationRecordOriginal = "+",
                  augmentedMutationRecordReplacement = "-",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.fromList
                      [ ("suite", [coveringTest]),
                        ("other-suite", [elsewhereTest])
                      ],
                  augmentedMutationRecordTimeoutMicros = 30000000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeChildTask
          (Just (TestBaselineMap (Map.fromList [(coveringTest, 11), (elsewhereTest, 22)])))
          record
          "suite"
          dir
        writtenManifest <- readAugmentedManifestFile dir
        writtenManifest `shouldBe` AugmentedManifest [AugmentedMutationGroup [record]]
        writtenBaseline <- readTestBaselineMapDirIfExists dir
        writtenBaseline `shouldBe` Just (TestBaselineMap (Map.singleton coveringTest 11))

    it "writes no baseline file when the run has no baselines" $
      -- An empty map is not the same as none: the child reorders whenever it
      -- finds one, and with no costs that still sorts pending and leafless
      -- subtrees last.
      withSystemTempDir "child-task-no-baselines" $ \dir -> do
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                  augmentedMutationRecordOperator = "Op",
                  augmentedMutationRecordOriginal = "+",
                  augmentedMutationRecordReplacement = "-",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.singleton "suite" [TestId (("covering", 0) :| [])],
                  augmentedMutationRecordTimeoutMicros = 30000000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeChildTask Nothing record "suite" dir
        (writtenDirs, writtenFiles) <- listDirRel dir
        (writtenDirs, map fromRelFile writtenFiles)
          `shouldBe` ([], ["manifest-augmented.json"])

  -- These tests write a stand-in suite executable and then run it.
  -- A process forked by a test running at the same time can inherit the
  -- descriptor the script was written through, and running the script then
  -- fails with "Text file busy", which the driver counts as a kill.
  describe "runMutationMode" $ sequential runMutationModeSpec

  describe "raceOffsets" $ do
    it "starts the first child at the first covering test" $
      raceOffsets 4 100 `shouldBe` 0 :| [25, 50, 75]
    it "starts no two children at the same covering test" $
      raceOffsets 4 2 `shouldBe` 0 :| [1]
    it "starts one child for a single covering test" $
      raceOffsets 4 1 `shouldBe` 0 :| []
    it "starts one child when only one may run" $
      raceOffsets 1 100 `shouldBe` 0 :| []

  describe "raceThresholdMicros" $ do
    it "gives children whose covering tests are cheap a second" $
      raceThresholdMicros 1000 `shouldBe` 1000000
    it "gives children twice what their covering tests cost when that is longer" $
      raceThresholdMicros 3000000 `shouldBe` 6000000
    it "does not overflow" $
      raceThresholdMicros maxBound `shouldBe` maxBound

  describe "raceChildren" $ do
    it "starts no other child while the first is within its time" $
      withSystemTempDir "race-children" $ \dir -> do
        let marker = dir </> [relfile|second-started|]
            child logName script =
              (dir </> logName, \h -> setStdout (useHandleOpen h) (proc "sh" ["-c", script]))
        result <-
          raceChildren
            (30 * 1000000)
            (30 * 1000000)
            ( child [relfile|first.log|] "sleep 0.2"
                :| [child [relfile|second.log|] ("touch '" ++ fromAbsFile marker ++ "'")]
            )
        result `shouldBe` Just (0, ExitSuccess)
        doesFileExist marker `shouldReturn` False

    it "lets a later child decide while an earlier one hangs" $
      withSystemTempDir "race-children" $ \dir -> do
        let child logName script =
              (dir </> logName, \h -> setStdout (useHandleOpen h) (proc "sh" ["-c", script]))
        result <-
          timeout (20 * 1000000) $
            raceChildren
              (30 * 1000000)
              100000
              (child [relfile|first.log|] "sleep 60" :| [child [relfile|second.log|] "exit 3"])
        result `shouldBe` Just (Just (1, ExitFailure 3))

    it "reports that the budget ran out when every child hangs" $
      withSystemTempDir "race-children" $ \dir -> do
        let child logName script =
              (dir </> logName, \h -> setStdout (useHandleOpen h) (proc "sh" ["-c", script]))
        result <-
          timeout (20 * 1000000) $
            raceChildren
              500000
              100000
              (child [relfile|first.log|] "sleep 60" :| [child [relfile|second.log|] "sleep 60"])
        result `shouldBe` Just Nothing

runMutationModeSpec :: Spec
runMutationModeSpec = do
  it "runs each mutation child in its suite's resource directory" $
    -- Regression test: the diff runner used to spawn mutation children
    -- with no working directory, so they ran in the invocation dir instead
    -- of the suite's resource dir that the coverage phase recorded covering
    -- tests against — producing false survivors.  Here a stand-in suite exe
    -- records its working directory; it must equal the configured resource
    -- dir, not the test process's own working dir.
    withSystemTempDir "mutate-resdir-manifest" $ \manifestDir ->
      withSystemTempDir "mutate-resdir-out" $ \outDir ->
        withSystemTempDir "mutate-resdir-res" $ \resourceDir -> do
          let cwdFile = manifestDir </> [relfile|child-cwd.txt|]
              exeFile = manifestDir </> [relfile|suite-exe|]
          -- A suite exe that ignores the driver's args, records its working
          -- directory, and exits 0 (so the mutation "survives").
          writeFile
            (fromAbsFile exeFile)
            (unlines ["#!/bin/sh", "pwd -P > '" ++ fromAbsFile cwdFile ++ "'", "exit 0"])
          perms <- getPermissions exeFile
          setPermissions exeFile (setOwnerExecutable True perms)
          let record =
                AugmentedMutationRecord
                  { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                    augmentedMutationRecordOperator = "Op",
                    augmentedMutationRecordOriginal = "+",
                    augmentedMutationRecordReplacement = "-",
                    augmentedMutationRecordModule = "M",
                    augmentedMutationRecordLine = 1,
                    augmentedMutationRecordEndLine = 1,
                    augmentedMutationRecordColStart = 1,
                    augmentedMutationRecordColEnd = 2,
                    augmentedMutationRecordSourceFile = Nothing,
                    augmentedMutationRecordSourceLines = [],
                    augmentedMutationRecordMutatedLines = [],
                    augmentedMutationRecordContextBefore = [],
                    augmentedMutationRecordContextAfter = [],
                    augmentedMutationRecordCoveringTests =
                      Map.singleton "suite" [TestId (("t", 0) :| [])],
                    augmentedMutationRecordTimeoutMicros = 30000000,
                    augmentedMutationRecordBinding = Nothing,
                    augmentedMutationRecordMitigation = Nothing
                  }
          writeAugmentedManifestFile
            manifestDir
            (AugmentedManifest [AugmentedMutationGroup [record]])
          _ <-
            runMutationMode
              False
              False
              manifestDir
              outDir
              Nothing
              Nothing
              defaultConcurrentChildren
              ( Map.singleton
                  "suite"
                  SuiteConfig
                    { suiteConfigExe = exeFile,
                      suiteConfigResourceDir = Just resourceDir
                    }
              )
          recorded <- readFile (fromAbsFile cwdFile)
          recordedDir <- parseAbsDir (takeWhile (/= '\n') recorded)
          canonRecorded <- canonicalizePath recordedDir
          canonResource <- canonicalizePath resourceDir
          canonRecorded `shouldBe` canonResource

  -- A child that starts at the first covering test hangs, as if the mutation
  -- made that test loop, and a child that starts anywhere else fails.
  it "kills a mutation without waiting for a child that hangs on a covering test" $
    withSystemTempDir "mutate-race" $ \dir -> do
      let exeFile = dir </> [relfile|suite-exe|]
      writeFile
        (fromAbsFile exeFile)
        ( unlines
            [ "#!/bin/sh",
              "case \"$*\" in",
              "  *'--mutation-start-offset 0'*) sleep 60 ;;",
              "  *) exit 1 ;;",
              "esac"
            ]
        )
      perms <- getPermissions exeFile
      setPermissions exeFile (setOwnerExecutable True perms)
      let record =
            AugmentedMutationRecord
              { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                augmentedMutationRecordOperator = "Op",
                augmentedMutationRecordOriginal = "+",
                augmentedMutationRecordReplacement = "-",
                augmentedMutationRecordModule = "M",
                augmentedMutationRecordLine = 1,
                augmentedMutationRecordEndLine = 1,
                augmentedMutationRecordColStart = 1,
                augmentedMutationRecordColEnd = 2,
                augmentedMutationRecordSourceFile = Nothing,
                augmentedMutationRecordSourceLines = [],
                augmentedMutationRecordMutatedLines = [],
                augmentedMutationRecordContextBefore = [],
                augmentedMutationRecordContextAfter = [],
                augmentedMutationRecordCoveringTests =
                  Map.singleton "suite" [TestId (("t", 0) :| []), TestId (("u", 0) :| [])],
                augmentedMutationRecordTimeoutMicros = 30000000,
                augmentedMutationRecordBinding = Nothing,
                augmentedMutationRecordMitigation = Nothing
              }
      writeAugmentedManifestFile
        dir
        (AugmentedManifest [AugmentedMutationGroup [record]])
      -- Well within the budget, which is what would end the hang otherwise.
      mReport <-
        timeout 20000000 $
          runMutationMode
            False
            False
            dir
            dir
            Nothing
            Nothing
            2
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
      fmap mutationRunReportMutations mReport
        `shouldBe` Just
          MutationTally
            { mutationTallyKilled = 1,
              mutationTallySurvived = 0,
              mutationTallyTimedOut = 0,
              mutationTallyUncovered = 0,
              mutationTallySkipped = 0
            }

  it "throws UnknownCoveringSuite when the manifest references a suite not in suiteExes" $
    withSystemTempDir "mutate-spec" $ \dir -> do
      let record =
            AugmentedMutationRecord
              { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                augmentedMutationRecordOperator = "Op",
                augmentedMutationRecordOriginal = "+",
                augmentedMutationRecordReplacement = "-",
                augmentedMutationRecordModule = "M",
                augmentedMutationRecordLine = 1,
                augmentedMutationRecordEndLine = 1,
                augmentedMutationRecordColStart = 1,
                augmentedMutationRecordColEnd = 2,
                augmentedMutationRecordSourceFile = Nothing,
                augmentedMutationRecordSourceLines = [],
                augmentedMutationRecordMutatedLines = [],
                augmentedMutationRecordContextBefore = [],
                augmentedMutationRecordContextAfter = [],
                augmentedMutationRecordCoveringTests = Map.singleton "absent-suite" [],
                augmentedMutationRecordTimeoutMicros = 30000000,
                augmentedMutationRecordBinding = Nothing,
                augmentedMutationRecordMitigation = Nothing
              }
      writeAugmentedManifestFile
        dir
        (AugmentedManifest [AugmentedMutationGroup [record]])
      result <-
        Exception.try $
          runMutationMode False False dir dir Nothing Nothing defaultConcurrentChildren Map.empty
      case result of
        Left (UnknownCoveringSuite name _) -> name `shouldBe` "absent-suite"
        Right _ -> expectationFailure "expected UnknownCoveringSuite to be thrown"

  it "reports a surviving control mutation as a passed control, excluded from the score" $
    -- A control (no-op) mutation is expected to survive.  Survival means the
    -- control passed, so it must NOT be counted as a surviving real mutation,
    -- and (with fail-fast on) it must NOT trip fail-fast and abort the run.
    withSystemTempDir "control-pass-manifest" $ \manifestDir ->
      withSystemTempDir "control-pass-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
        writeFile (fromAbsFile exeFile) (unlines ["#!/bin/sh", "exit 0"])
        perms <- getPermissions exeFile
        setPermissions exeFile (setOwnerExecutable True perms)
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Control", "1", "1", "2", "no-op", "0"],
                  augmentedMutationRecordOperator = controlOperatorName,
                  augmentedMutationRecordOriginal = "no-op",
                  augmentedMutationRecordReplacement = "no-op",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.singleton "suite" [TestId (("t", 0) :| [])],
                  augmentedMutationRecordTimeoutMicros = 30000000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeAugmentedManifestFile
          manifestDir
          (AugmentedManifest [AugmentedMutationGroup [record]])
        report <-
          runMutationMode
            True
            False
            manifestDir
            outDir
            Nothing
            Nothing
            defaultConcurrentChildren
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
        controlTallyPassed (mutationRunReportControls report) `shouldBe` 1
        controlTallyFailed (mutationRunReportControls report) `shouldBe` 0
        mutationTallySurvived (mutationRunReportMutations report) `shouldBe` 0
        mutationTallyKilled (mutationRunReportMutations report) `shouldBe` 0

  it "records a killed control as a failed control, separate from the kill score" $
    -- A killed control means the suite is unsound (flaky/nondeterministic) or
    -- the harness is buggy.  It is recorded as a failed control (not a kill);
    -- a failed control fails the run, but runMutationMode itself still returns
    -- the report so the caller can decide the exit code.
    withSystemTempDir "control-fail-manifest" $ \manifestDir ->
      withSystemTempDir "control-fail-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
        writeFile (fromAbsFile exeFile) (unlines ["#!/bin/sh", "exit 1"])
        perms <- getPermissions exeFile
        setPermissions exeFile (setOwnerExecutable True perms)
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Control", "1", "1", "2", "no-op", "0"],
                  augmentedMutationRecordOperator = controlOperatorName,
                  augmentedMutationRecordOriginal = "no-op",
                  augmentedMutationRecordReplacement = "no-op",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.singleton "suite" [TestId (("t", 0) :| [])],
                  augmentedMutationRecordTimeoutMicros = 30000000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeAugmentedManifestFile
          manifestDir
          (AugmentedManifest [AugmentedMutationGroup [record]])
        report <-
          runMutationMode
            True
            False
            manifestDir
            outDir
            Nothing
            Nothing
            defaultConcurrentChildren
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
        controlTallyFailed (mutationRunReportControls report) `shouldBe` 1
        controlTallyPassed (mutationRunReportControls report) `shouldBe` 0
        mutationTallyKilled (mutationRunReportMutations report) `shouldBe` 0
        mutationTallySurvived (mutationRunReportMutations report) `shouldBe` 0

  it "keeps the output of the run that killed a control" $
    -- A control is a no-op, so a kill means the suite is unsound.  The
    -- child's output is the only place the test that killed it is named,
    -- and without it the flaky test behind a control failure cannot be
    -- found from the report at all.
    withSystemTempDir "mutate-control-manifest" $ \manifestDir ->
      withSystemTempDir "mutate-control-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
        writeFile
          (fromAbsFile exeFile)
          (unlines ["#!/bin/sh", "echo 'FAIL the flaky one'", "exit 1"])
        perms <- getPermissions exeFile
        setPermissions exeFile (setOwnerExecutable True perms)
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Control", "1", "1", "2"],
                  augmentedMutationRecordOperator = controlOperatorName,
                  augmentedMutationRecordOriginal = "no-op",
                  augmentedMutationRecordReplacement = "no-op",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.singleton "suite" [TestId (("t", 0) :| [])],
                  augmentedMutationRecordTimeoutMicros = 30000000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeAugmentedManifestFile
          manifestDir
          (AugmentedManifest [AugmentedMutationGroup [record]])
        report <-
          runMutationMode
            False
            False
            manifestDir
            outDir
            Nothing
            Nothing
            defaultConcurrentChildren
            ( Map.singleton
                "suite"
                SuiteConfig
                  { suiteConfigExe = exeFile,
                    suiteConfigResourceDir = Nothing
                  }
            )
        let outcomes = concatMap mutationGroupReportOutcomes (mutationRunReportGroups report)
        case [cf | OutcomeControlFailed cf <- outcomes] of
          [cf] -> case controlFailedMutationLogFile cf of
            Nothing -> expectationFailure "the killed control kept no log to name its test"
            Just relFile -> do
              contents <- readFile (fromAbsFile (outDir </> relFile))
              contents `shouldContain` "FAIL the flaky one"
          other -> expectationFailure ("expected exactly one control failure, got " ++ show (length other))

  it "keeps no output for an ordinary killed mutation" $
    -- The overwhelming majority of a healthy run is kills, and their output
    -- says nothing, so keeping it would be a log per mutation.
    withSystemTempDir "mutate-killed-manifest" $ \manifestDir ->
      withSystemTempDir "mutate-killed-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
        writeFile
          (fromAbsFile exeFile)
          (unlines ["#!/bin/sh", "echo 'killed it'", "exit 1"])
        perms <- getPermissions exeFile
        setPermissions exeFile (setOwnerExecutable True perms)
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                  augmentedMutationRecordOperator = "Op",
                  augmentedMutationRecordOriginal = "+",
                  augmentedMutationRecordReplacement = "-",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.singleton "suite" [TestId (("t", 0) :| [])],
                  augmentedMutationRecordTimeoutMicros = 30000000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeAugmentedManifestFile
          manifestDir
          (AugmentedManifest [AugmentedMutationGroup [record]])
        _ <-
          runMutationMode
            False
            False
            manifestDir
            outDir
            Nothing
            Nothing
            defaultConcurrentChildren
            ( Map.singleton
                "suite"
                SuiteConfig
                  { suiteConfigExe = exeFile,
                    suiteConfigResourceDir = Nothing
                  }
            )
        logs <- listDirRel outDir
        filter (isInfixOf "control-failure-" . fromRelFile) (snd logs) `shouldBe` []

  it "gives a mutation that only overran its budget another go" $
    -- A kill and a survival are observations and stand on the first run;
    -- repeating either would bias the score towards whatever we repeated
    -- into.  An overrun is not an observation, so it is worth another go: on
    -- a loaded machine a run exceeds ten times its idle baseline with
    -- nothing wrong, and the run it belongs to is far too expensive to throw
    -- away for that.
    --
    -- The suite here overruns its timeout once and is prompt afterwards, so
    -- the mutation survives only if the overrun was retried.
    withSystemTempDir "overrun-retry-manifest" $ \manifestDir ->
      withSystemTempDir "overrun-retry-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
            slowOnceFile = manifestDir </> [relfile|slow-once|]
        writeFile
          (fromAbsFile exeFile)
          ( unlines
              [ "#!/bin/sh",
                "if [ ! -e '" ++ fromAbsFile slowOnceFile ++ "' ]; then",
                "  touch '" ++ fromAbsFile slowOnceFile ++ "'",
                "  sleep 5",
                "fi",
                "exit 0"
              ]
          )
        perms <- getPermissions exeFile
        setPermissions exeFile (setOwnerExecutable True perms)
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                  augmentedMutationRecordOperator = "Op",
                  augmentedMutationRecordOriginal = "+",
                  augmentedMutationRecordReplacement = "-",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.singleton "suite" [TestId (("t", 0) :| [])],
                  augmentedMutationRecordTimeoutMicros = 200000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeAugmentedManifestFile
          manifestDir
          (AugmentedManifest [AugmentedMutationGroup [record]])
        report <-
          runMutationMode
            False
            False
            manifestDir
            outDir
            Nothing
            Nothing
            defaultConcurrentChildren
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
        mutationTallySurvived (mutationRunReportMutations report) `shouldBe` 1
        mutationTallyTimedOut (mutationRunReportMutations report) `shouldBe` 0

  it "counts a mutation that kept overrunning as killed, and as timed out" $
    -- A suite that never finishes is a suite that noticed: a mutation easily
    -- turns a loop into one that never ends, and that is a kill.  The
    -- overrun is already retried, so one that survives that is the
    -- mutation's doing rather than the machine's.  It is recorded as timed
    -- out as well, so the report says which kills were of that shape.
    withSystemTempDir "overrun-tally-manifest" $ \manifestDir ->
      withSystemTempDir "overrun-tally-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
        writeFile (fromAbsFile exeFile) (unlines ["#!/bin/sh", "sleep 5", "exit 0"])
        perms <- getPermissions exeFile
        setPermissions exeFile (setOwnerExecutable True perms)
        let record =
              AugmentedMutationRecord
                { augmentedMutationRecordId = MutationId ["M", "Op", "1", "1", "2"],
                  augmentedMutationRecordOperator = "Op",
                  augmentedMutationRecordOriginal = "+",
                  augmentedMutationRecordReplacement = "-",
                  augmentedMutationRecordModule = "M",
                  augmentedMutationRecordLine = 1,
                  augmentedMutationRecordEndLine = 1,
                  augmentedMutationRecordColStart = 1,
                  augmentedMutationRecordColEnd = 2,
                  augmentedMutationRecordSourceFile = Nothing,
                  augmentedMutationRecordSourceLines = [],
                  augmentedMutationRecordMutatedLines = [],
                  augmentedMutationRecordContextBefore = [],
                  augmentedMutationRecordContextAfter = [],
                  augmentedMutationRecordCoveringTests =
                    Map.singleton "suite" [TestId (("t", 0) :| [])],
                  augmentedMutationRecordTimeoutMicros = 200000,
                  augmentedMutationRecordBinding = Nothing,
                  augmentedMutationRecordMitigation = Nothing
                }
        writeAugmentedManifestFile
          manifestDir
          (AugmentedManifest [AugmentedMutationGroup [record]])
        report <-
          runMutationMode
            False
            False
            manifestDir
            outDir
            Nothing
            Nothing
            defaultConcurrentChildren
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
        mutationTallyTimedOut (mutationRunReportMutations report) `shouldBe` 1
        mutationTallyKilled (mutationRunReportMutations report) `shouldBe` 1
        mutationTallySurvived (mutationRunReportMutations report) `shouldBe` 0
