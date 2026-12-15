{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.CoverageSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Path (fromAbsFile, reldir, relfile, (</>))
import Path.IO (withSystemTempDir)
import System.Timeout (timeout)
import Test.QuickCheck (choose, forAll)
import Test.Syd
import Test.Syd.Mutation.AugmentedManifest (AugmentedManifest (..), AugmentedMutationGroup (..), AugmentedMutationRecord (..), readAugmentedManifestFile)
import Test.Syd.Mutation.Driver.Coverage
  ( MutationBudgetPolicy (..),
    annotateRecord,
    childStartupMutationId,
    childStartupTestId,
    controlCoveringTestLimit,
    defaultMutationBudgetPolicy,
    measureChildStartupMicros,
    mutationBudgetMicros,
    runCoverageMode,
  )
import Test.Syd.Mutation.Driver.Executable (writeExecutableFile)
import Test.Syd.Mutation.Driver.OptParse (ChildCapabilities (..))
import Test.Syd.Mutation.Manifest (MutationGroup (..), MutationManifest (..), MutationRecord (..), controlOperatorName, writeManifestFile)
import Test.Syd.Mutation.Runtime (MutationId (..))
import Test.Syd.Mutation.TestBaselineMap (TestBaselineMap (..), writeTestBaselineMapFile)
import Test.Syd.Mutation.TestCoverageMap (TestCoverageMap (..), writeTestCoverageMapFile)
import Test.Syd.Mutation.TestId (TestId (..))

spec :: Spec
spec = do
  describe "mutationBudgetMicros" $ do
    it "gives a mutation whose tests take no time its startup plus the floor" $
      mutationBudgetMicros
        MutationBudgetPolicy
          { mutationBudgetPolicyFloorMicros = 2_000_000,
            mutationBudgetPolicyBaselineMultiplier = 5
          }
        50_000
        0
        `shouldBe` 2_050_000

    it "gives a mutation whose tests are slow its startup plus a multiple of their baselines" $
      mutationBudgetMicros
        MutationBudgetPolicy
          { mutationBudgetPolicyFloorMicros = 2_000_000,
            mutationBudgetPolicyBaselineMultiplier = 5
          }
        50_000
        1_000_000
        `shouldBe` 5_050_000

    it "gives a mutation its startup on top of both the floor and the multiple of its baselines" $
      forAll (choose (0, 100_000_000)) $ \floorMicros ->
        forAll (choose (1, 100)) $ \multiplier ->
          forAll (choose (0, 10_000_000)) $ \startup ->
            forAll (choose (0, 1_000_000_000)) $ \baselineSum -> do
              let budget =
                    mutationBudgetMicros
                      MutationBudgetPolicy
                        { mutationBudgetPolicyFloorMicros = floorMicros,
                          mutationBudgetPolicyBaselineMultiplier = multiplier
                        }
                      startup
                      baselineSum
              budget `shouldSatisfy` (>= startup + floorMicros)
              budget `shouldSatisfy` (>= startup + multiplier * baselineSum)

  describe "measureChildStartupMicros" $ do
    it "takes at least as long as the child does" $
      withSystemTempDir "child-startup" $ \tmpDir -> do
        let exeFile = tmpDir </> [relfile|suite-exe|]
        writeExecutableFile exeFile (unlines ["#!/bin/sh", "sleep 0.2"])
        startup <- measureChildStartupMicros 60_000_000 [] "suite" exeFile
        startup `shouldSatisfy` (>= 200_000)

    it "takes the limit when the child does not finish within it" $
      withSystemTempDir "child-startup" $ \tmpDir -> do
        let exeFile = tmpDir </> [relfile|suite-exe|]
        writeExecutableFile exeFile (unlines ["#!/bin/sh", "exec sleep 3600"])
        startup <- measureChildStartupMicros 200_000 [] "suite" exeFile
        startup `shouldBe` 200_000

    it "measures a child that fails, as one that runs no test does" $
      -- Sydtest fails a run in which no test ran.
      withSystemTempDir "child-startup" $ \tmpDir -> do
        let exeFile = tmpDir </> [relfile|suite-exe|]
        writeExecutableFile exeFile (unlines ["#!/bin/sh", "sleep 0.2", "exit 1"])
        startup <- measureChildStartupMicros 60_000_000 [] "suite" exeFile
        startup `shouldSatisfy` (\s -> s >= 200_000 && s < 60_000_000)

    it "gives the child a mutation that no site has and a covering test that no suite has" $
      -- A child given no covering tests at all runs every test in its suite.
      withSystemTempDir "child-startup" $ \tmpDir -> do
        let exeFile = tmpDir </> [relfile|suite-exe|]
            taskFile = tmpDir </> [relfile|manifest-augmented.json|]
        writeExecutableFile
          exeFile
          ( unlines
              [ "#!/bin/sh",
                "while [ \"$#\" -gt 0 ]; do",
                "  if [ \"$1\" = --mutation-augmented-manifest-dir ]; then cp \"$2/manifest-augmented.json\" '" ++ fromAbsFile taskFile ++ "'; fi",
                "  shift",
                "done"
              ]
          )
        _ <- measureChildStartupMicros 60_000_000 [] "suite" exeFile
        AugmentedManifest groups <- readAugmentedManifestFile tmpDir
        [ (augmentedMutationRecordId r, augmentedMutationRecordCoveringTests r)
          | AugmentedMutationGroup rs <- groups,
            r <- rs
          ]
          `shouldBe` [(childStartupMutationId, Map.singleton "suite" [childStartupTestId])]

    it "starts the child with the RTS flags the suite's mutation children get" $
      -- The startup is part of every budget, so measuring a start that is
      -- faster than a mutation child's would make budgets too short.
      withSystemTempDir "child-startup" $ \tmpDir -> do
        let exeFile = tmpDir </> [relfile|suite-exe|]
            argsFile = tmpDir </> [relfile|args|]
        writeExecutableFile
          exeFile
          ( unlines
              [ "#!/bin/sh",
                "for arg in \"$@\"; do",
                "  case \"$arg\" in +RTS|-RTS|-N*) echo \"$arg\" >> '" ++ fromAbsFile argsFile ++ "';; esac",
                "done"
              ]
          )
        _ <- measureChildStartupMicros 60_000_000 ["-N2"] "suite" exeFile
        recorded <- readFile (fromAbsFile argsFile)
        recorded `shouldBe` concat (replicate 3 (unlines ["+RTS", "-N2", "-RTS"]))

  describe "annotateRecord" annotateRecordSpec

  describe "runCoverageMode" $
    it "finishes when the suite never starts under one of its mutations" $
      -- A mutation in code that runs while the spec forest is defined, such as
      -- a top-level value used in a describe, can make a child that has it
      -- active loop before it runs any test.
      withSystemTempDir "coverage-mode" $ \tmpDir -> do
        let manifestDir = tmpDir </> [reldir|manifest|]
            augDir = tmpDir </> [reldir|augmented|]
            exeFile = tmpDir </> [relfile|suite-exe|]
            coverageFile = tmpDir </> [relfile|coverage.json|]
            baselineFile = tmpDir </> [relfile|baseline.json|]
            test = TestId (("t", 0) :| [])
        writeManifestFile
          manifestDir
          "M"
          ( MutationManifest
              [ MutationGroup
                  [ MutationRecord
                      { mutRecId = MutationId ["M", "Op", "1", "1", "2"],
                        mutRecOperator = "Op",
                        mutRecOriginal = "+",
                        mutRecReplacement = "-",
                        mutRecModule = "M",
                        mutRecLine = 1,
                        mutRecEndLine = 1,
                        mutRecColStart = 1,
                        mutRecColEnd = 2,
                        mutRecSourceFile = Nothing,
                        mutRecSourceLines = [],
                        mutRecMutatedLines = [],
                        mutRecContextBefore = [],
                        mutRecContextAfter = [],
                        mutRecCoveringTests = Nothing,
                        mutRecBinding = Nothing,
                        mutRecMitigation = Nothing
                      }
                  ]
              ]
          )
        writeTestCoverageMapFile (fromAbsFile coverageFile) (TestCoverageMap (Map.singleton test Set.empty))
        writeTestBaselineMapFile (fromAbsFile baselineFile) (TestBaselineMap (Map.singleton test 1_000))
        writeExecutableFile
          exeFile
          ( unlines
              [ "#!/bin/sh",
                "case \"$1\" in",
                "  --mutation-coverage-list) echo t ;;",
                "  --mutation-coverage-one) cp '" ++ fromAbsFile coverageFile ++ "' \"$4\"; cp '" ++ fromAbsFile baselineFile ++ "' \"$6\" ;;",
                "  --mutation-one) if [ \"$2\" = M/Op/1/1/2 ]; then exec sleep 3600; fi ;;",
                "esac"
              ]
          )
        finished <- timeout 30_000_000 $ runCoverageMode False [manifestDir] augDir Nothing 0 ChildCapabilitiesAsLinked "suite" exeFile
        finished `shouldBe` Just ()

annotateRecordSpec :: Spec
annotateRecordSpec = do
  it "keeps every covering test of an ordinary mutation" $ do
    let tests = [TestId ((name, 0) :| []) | name <- ["a", "b", "c"]]
    let record =
          MutationRecord
            { mutRecId = MutationId ["M", "Op", "1", "1", "2"],
              mutRecOperator = "Op",
              mutRecOriginal = "+",
              mutRecReplacement = "-",
              mutRecModule = "M",
              mutRecLine = 1,
              mutRecEndLine = 1,
              mutRecColStart = 1,
              mutRecColEnd = 2,
              mutRecSourceFile = Nothing,
              mutRecSourceLines = [],
              mutRecMutatedLines = [],
              mutRecContextBefore = [],
              mutRecContextAfter = [],
              mutRecCoveringTests = Nothing,
              mutRecBinding = Nothing,
              mutRecMitigation = Nothing
            }
    let annotated =
          annotateRecord
            defaultMutationBudgetPolicy
            "suite"
            50_000
            (Map.singleton (mutRecId record) (Set.fromList tests))
            (Map.fromList (zip tests [1_000_000, 2_000_000, 3_000_000]))
            record
    map augmentedMutationRecordCoveringTests annotated
      `shouldBe` [Map.singleton "suite" tests]
    map augmentedMutationRecordTimeoutMicros annotated
      `shouldBe` [mutationBudgetMicros defaultMutationBudgetPolicy 50_000 6_000_000]

  it "keeps a bounded sample of a control's covering tests" $ do
    -- A control runs every covering test it is given rather than stopping at
    -- the one that kills the mutation, so what it is given is capped.  Which
    -- ones follow from the mutation's id, so a rerun of the same coverage
    -- picks the same tests; the budget follows them because it is derived
    -- from them.
    let tests =
          [ TestId ((T.pack ("test-" ++ show i), 0) :| [])
          | i <- [1 .. controlCoveringTestLimit + 2]
          ]
    let record =
          MutationRecord
            { mutRecId = MutationId ["M", "Control", "1", "1", "2", "no-op", "0"],
              mutRecOperator = controlOperatorName,
              mutRecOriginal = "no-op",
              mutRecReplacement = "no-op",
              mutRecModule = "M",
              mutRecLine = 1,
              mutRecEndLine = 1,
              mutRecColStart = 1,
              mutRecColEnd = 2,
              mutRecSourceFile = Nothing,
              mutRecSourceLines = [],
              mutRecMutatedLines = [],
              mutRecContextBefore = [],
              mutRecContextAfter = [],
              mutRecCoveringTests = Nothing,
              mutRecBinding = Nothing,
              mutRecMitigation = Nothing
            }
    let annotate =
          annotateRecord
            defaultMutationBudgetPolicy
            "suite"
            50_000
            (Map.singleton (mutRecId record) (Set.fromList tests))
            (Map.fromList [(t, 1_000_000) | t <- tests])
            record
    let kept = concatMap (Map.findWithDefault [] "suite" . augmentedMutationRecordCoveringTests) annotate
    length kept `shouldBe` controlCoveringTestLimit
    Set.difference (Set.fromList kept) (Set.fromList tests) `shouldBe` Set.empty
    -- The cost of the ten it kept, rather than of all twelve.
    map augmentedMutationRecordTimeoutMicros annotate
      `shouldBe` [mutationBudgetMicros defaultMutationBudgetPolicy 50_000 (fromIntegral controlCoveringTestLimit * 1_000_000)]

  it "keeps every covering test of a control that has fewer than the cap" $ do
    let tests = [TestId ((T.pack ("test-" ++ show i), 0) :| []) | i <- [1 .. 3 :: Int]]
    let record =
          MutationRecord
            { mutRecId = MutationId ["M", "Control", "1", "1", "2", "no-op", "0"],
              mutRecOperator = controlOperatorName,
              mutRecOriginal = "no-op",
              mutRecReplacement = "no-op",
              mutRecModule = "M",
              mutRecLine = 1,
              mutRecEndLine = 1,
              mutRecColStart = 1,
              mutRecColEnd = 2,
              mutRecSourceFile = Nothing,
              mutRecSourceLines = [],
              mutRecMutatedLines = [],
              mutRecContextBefore = [],
              mutRecContextAfter = [],
              mutRecCoveringTests = Nothing,
              mutRecBinding = Nothing,
              mutRecMitigation = Nothing
            }
    let annotated =
          annotateRecord
            defaultMutationBudgetPolicy
            "suite"
            50_000
            (Map.singleton (mutRecId record) (Set.fromList tests))
            Map.empty
            record
    map (Set.fromList . Map.findWithDefault [] "suite" . augmentedMutationRecordCoveringTests) annotated
      `shouldBe` [Set.fromList tests]
