{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.MutateSpec (spec) where

import qualified Control.Exception as Exception
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Path (fromAbsFile, fromRelFile, parseAbsDir, relfile, (</>))
import Path.IO (canonicalizePath, listDirRel, withSystemTempDir)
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
import Test.Syd.Mutation.Driver.Executable (writeExecutableFile)
import Test.Syd.Mutation.Driver.Mutate (UnknownCoveringSuite (..), overrunAttemptBudgets, runMutationMode, scheduleGroups, writeChildTask)
import Test.Syd.Mutation.Driver.OptParse (ChildCapabilities (..), SuiteConfig (..))
import Test.Syd.Mutation.Manifest (controlOperatorName)
import Test.Syd.Mutation.Runtime (MutationId (..))
import Test.Syd.Mutation.TestBaselineMap (TestBaselineMap (..), readTestBaselineMapDirIfExists)
import Test.Syd.Mutation.TestId (TestId (..))
import Test.Syd.Validity (forAllValid)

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

  describe "overrunAttemptBudgets" $
    it "gives a mutation two attempts with the whole budget" $
      -- An overrun is taken at face value only when it happened with the whole
      -- budget twice, because that is the budget the coverage phase's
      -- reasoning holds for.
      forAllValid $ \budget ->
        overrunAttemptBudgets budget `shouldBe` (budget :| [budget])

  describe "runMutationMode" runMutationModeSpec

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
          writeExecutableFile
            exeFile
            (unlines ["#!/bin/sh", "pwd -P > '" ++ fromAbsFile cwdFile ++ "'", "exit 0"])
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
              ChildCapabilitiesAsLinked
              Nothing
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

  describe "child RTS options" $ do
    it "starts each mutation child with the requested capabilities and heap cap" $
      withSystemTempDir "mutate-rts-manifest" $ \manifestDir ->
        withSystemTempDir "mutate-rts-out" $ \outDir -> do
          let rtsFile = manifestDir </> [relfile|child-rts.txt|]
              exeFile = manifestDir </> [relfile|suite-exe|]
          -- A suite exe that records the RTS block of each command line it is
          -- started with, and exits 0.
          writeExecutableFile
            exeFile
            ( unlines
                [ "#!/bin/sh",
                  "inrts=",
                  "out=",
                  "for a in \"$@\"; do",
                  "  case \"$a\" in",
                  "    +RTS) inrts=1; out=\"$a\" ;;",
                  "    -RTS) inrts=; out=\"$out $a\" ;;",
                  "    *) if [ -n \"$inrts\" ]; then out=\"$out $a\"; fi ;;",
                  "  esac",
                  "done",
                  "echo \"$out\" >> '" ++ fromAbsFile rtsFile ++ "'",
                  "exit 0"
                ]
            )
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
              (Just "4g")
              (ChildCapabilities 2)
              Nothing
              ( Map.singleton
                  "suite"
                  SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
              )
          recorded <- readFile (fromAbsFile rtsFile)
          -- The first start is the driver asking whether the suite accepts the
          -- flags at all.
          lines recorded `shouldBe` ["+RTS -N2 -M4g -RTS", "+RTS -N2 -M4g -RTS"]

    it "does not kill a mutation because its suite refuses RTS options" $
      -- A suite linked with -rtsopts=none exits with a failure when it is
      -- started with any RTS option, before running a test.
      withSystemTempDir "mutate-rtsopts-none-manifest" $ \manifestDir ->
        withSystemTempDir "mutate-rtsopts-none-out" $ \outDir -> do
          let exeFile = manifestDir </> [relfile|suite-exe|]
          writeExecutableFile
            exeFile
            ( unlines
                [ "#!/bin/sh",
                  "for a in \"$@\"; do",
                  "  if [ \"$a\" = +RTS ]; then",
                  "    echo 'suite-exe: RTS options are disabled. Link with -rtsopts to enable them.' >&2",
                  "    exit 1",
                  "  fi",
                  "done",
                  "exit 0"
                ]
            )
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
          report <-
            runMutationMode
              False
              False
              manifestDir
              outDir
              Nothing
              (ChildCapabilities 2)
              Nothing
              ( Map.singleton
                  "suite"
                  SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
              )
          mutationRunReportMutations report
            `shouldBe` MutationTally
              { mutationTallyKilled = 0,
                mutationTallySurvived = 1,
                mutationTallyTimedOut = 0,
                mutationTallyUncovered = 0,
                mutationTallySkipped = 0
              }

    it "starts a mutation child without the heap cap its suite refuses, keeping the capability count" $
      -- A suite linked with GHC's default -rtsopts=some accepts -N but exits
      -- with a failure when it is started with -M, before running a test.
      withSystemTempDir "mutate-rtsopts-some-manifest" $ \manifestDir ->
        withSystemTempDir "mutate-rtsopts-some-out" $ \outDir -> do
          let rtsFile = manifestDir </> [relfile|child-rts.txt|]
              exeFile = manifestDir </> [relfile|suite-exe|]
          -- Records the RTS block of each mutation child it is started as.
          writeExecutableFile
            exeFile
            ( unlines
                [ "#!/bin/sh",
                  "inrts=",
                  "out=",
                  "child=",
                  "for a in \"$@\"; do",
                  "  case \"$a\" in",
                  "    -M*) echo 'suite-exe: Most RTS options are disabled. Link with -rtsopts to enable them.' >&2; exit 1 ;;",
                  "    --mutation-one) child=1 ;;",
                  "    +RTS) inrts=1; out=\"$a\" ;;",
                  "    -RTS) inrts=; out=\"$out $a\" ;;",
                  "    *) if [ -n \"$inrts\" ]; then out=\"$out $a\"; fi ;;",
                  "  esac",
                  "done",
                  "if [ -n \"$child\" ]; then echo \"$out\" >> '" ++ fromAbsFile rtsFile ++ "'; fi",
                  "exit 0"
                ]
            )
          writeFile (fromAbsFile rtsFile) ""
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
          report <-
            runMutationMode
              False
              False
              manifestDir
              outDir
              (Just "4g")
              (ChildCapabilities 2)
              Nothing
              ( Map.singleton
                  "suite"
                  SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
              )
          recorded <- readFile (fromAbsFile rtsFile)
          (mutationRunReportMutations report, lines recorded)
            `shouldBe` ( MutationTally
                           { mutationTallyKilled = 0,
                             mutationTallySurvived = 1,
                             mutationTallyTimedOut = 0,
                             mutationTallyUncovered = 0,
                             mutationTallySkipped = 0
                           },
                         ["+RTS -N2 -RTS"]
                       )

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
          runMutationMode False False dir dir Nothing ChildCapabilitiesAsLinked Nothing Map.empty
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
        writeExecutableFile exeFile (unlines ["#!/bin/sh", "exit 0"])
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
            ChildCapabilitiesAsLinked
            Nothing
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
        writeExecutableFile exeFile (unlines ["#!/bin/sh", "exit 1"])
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
            ChildCapabilitiesAsLinked
            Nothing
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
        writeExecutableFile
          exeFile
          (unlines ["#!/bin/sh", "echo 'FAIL the flaky one'", "exit 1"])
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
            ChildCapabilitiesAsLinked
            Nothing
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
        writeExecutableFile
          exeFile
          (unlines ["#!/bin/sh", "echo 'killed it'", "exit 1"])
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
            ChildCapabilitiesAsLinked
            Nothing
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
        writeExecutableFile
          exeFile
          ( unlines
              [ "#!/bin/sh",
                "if [ ! -e '" ++ fromAbsFile slowOnceFile ++ "' ]; then",
                "  touch '" ++ fromAbsFile slowOnceFile ++ "'",
                "  sleep 5",
                "fi",
                "exit 0"
              ]
          )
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
            ChildCapabilitiesAsLinked
            Nothing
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
        writeExecutableFile exeFile (unlines ["#!/bin/sh", "sleep 5", "exit 0"])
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
            ChildCapabilitiesAsLinked
            Nothing
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
        mutationTallyTimedOut (mutationRunReportMutations report) `shouldBe` 1
        mutationTallyKilled (mutationRunReportMutations report) `shouldBe` 1
        mutationTallySurvived (mutationRunReportMutations report) `shouldBe` 0

  it "runs a mutation that keeps overrunning twice" $
    -- A mutation that loops spends its whole budget on every attempt, so each
    -- one beyond the second is a budget's worth of time spent on learning
    -- nothing.
    withSystemTempDir "overrun-attempts-manifest" $ \manifestDir ->
      withSystemTempDir "overrun-attempts-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
            attemptsFile = manifestDir </> [relfile|attempts|]
        writeExecutableFile
          exeFile
          ( unlines
              [ "#!/bin/sh",
                "echo attempt >> '" ++ fromAbsFile attemptsFile ++ "'",
                "sleep 5",
                "exit 0"
              ]
          )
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
                  augmentedMutationRecordTimeoutMicros = 300000,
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
            ChildCapabilitiesAsLinked
            Nothing
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
        attempts <- readFile (fromAbsFile attemptsFile)
        lines attempts `shouldBe` ["attempt", "attempt"]

  it "does not count a mutation as overrunning when it finishes within its whole budget" $
    -- Only an attempt with the whole budget may decide that the mutation
    -- overran.
    withSystemTempDir "overrun-whole-budget-manifest" $ \manifestDir ->
      withSystemTempDir "overrun-whole-budget-out" $ \outDir -> do
        let exeFile = manifestDir </> [relfile|suite-exe|]
        writeExecutableFile exeFile (unlines ["#!/bin/sh", "sleep 2", "exit 0"])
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
                  augmentedMutationRecordTimeoutMicros = 4500000,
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
            ChildCapabilitiesAsLinked
            Nothing
            ( Map.singleton
                "suite"
                SuiteConfig {suiteConfigExe = exeFile, suiteConfigResourceDir = Nothing}
            )
        mutationRunReportMutations report
          `shouldBe` MutationTally
            { mutationTallyKilled = 0,
              mutationTallySurvived = 1,
              mutationTallyTimedOut = 0,
              mutationTallyUncovered = 0,
              mutationTallySkipped = 0
            }
