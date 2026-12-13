{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.Syd.Mutation.Driver.DynamicSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.QuickCheck (forAll, sublistOf)
import Test.Syd
import Test.Syd.Mutation.AugmentedManifest
import Test.Syd.Mutation.Driver.Coverage (buildAugmentedManifest)
import Test.Syd.Mutation.Driver.Dynamic
import Test.Syd.Mutation.Driver.Gen ()
import Test.Syd.Mutation.Driver.Mutate (mutationRunReportOf)
import Test.Syd.Mutation.Manifest (MutationGroup (..), MutationManifest (..), MutationRecord (..))
import Test.Syd.Mutation.Runtime (MutationId (..))
import Test.Syd.Mutation.TestId (TestId (..))
import Test.Syd.Validity
import Test.Syd.Validity.Aeson (jsonSpec)

spec :: Spec
spec = do
  describe "DynamicContext" $ do
    genValidSpec @DynamicContext
    jsonSpec @DynamicContext
  describe "SpecExe" $ do
    genValidSpec @SpecExe
    jsonSpec @SpecExe
  describe "CoveragePlanConfig" $ do
    genValidSpec @CoveragePlanConfig
    jsonSpec @CoveragePlanConfig
  describe "TestCoverage" $ do
    genValidSpec @TestCoverage
    jsonSpec @TestCoverage
  describe "SpecCoverage" $ do
    genValidSpec @SpecCoverage
    jsonSpec @SpecCoverage
  describe "MutationPlanConfig" $ do
    genValidSpec @MutationPlanConfig
    jsonSpec @MutationPlanConfig
  describe "MutationTask" $ do
    genValidSpec @MutationTask
    jsonSpec @MutationTask
  describe "Verdict" $
    genValidSpec @Verdict
  describe "VerdictEntry" $
    genValidSpec @VerdictEntry
  describe "AggregateConfig" $ do
    genValidSpec @AggregateConfig
    jsonSpec @AggregateConfig

  describe "coverageOfTest" $
    it "gives back, from the coverage of each test alone, the augmented manifest of all of them" $
      forAllValid $ \manifest ->
        forAllValid $ \tests -> do
          let ids = [mutRecId r | let MutationManifest groups = manifest, MutationGroup rs <- groups, r <- rs]
          forAll (mapM (\t -> (,) t <$> sublistOf ids) (Set.toList tests)) $ \coveredByTest ->
            forAllValid $ \baselines -> do
              let suite = "suite"
              let coverage =
                    Map.unionsWith
                      Set.union
                      [Map.fromList [(mid, Set.singleton t) | mid <- covered] | (t, covered) <- coveredByTest]
              let alone t covered =
                    buildAugmentedManifest
                      suite
                      (Map.fromList [(mid, Set.singleton t) | mid <- covered])
                      (Map.restrictKeys baselines (Set.singleton t))
                      manifest
              let reassembled =
                    Map.unionsWith
                      Set.union
                      [coverageOfTest suite t (alone t covered) | (t, covered) <- coveredByTest]
              buildAugmentedManifest suite reassembled baselines manifest
                `shouldBe` buildAugmentedManifest suite coverage baselines manifest

  describe "planGroup" $ do
    it "plans nothing for an empty group" $
      planGroup [] `shouldBe` []
    it "decides a group whose first mutation no test covers: uncovered, then skipped" $
      forAllValid $ \(first, rest) -> do
        let uncovered r = r {augmentedMutationRecordCoveringTests = Map.empty}
        planGroup (uncovered first : rest)
          `shouldBe` ( StepDecided (VerdictEntry (augmentedMutationRecordId first) VerdictUncovered)
                         : [StepDecided (VerdictEntry (augmentedMutationRecordId r) VerdictSkipped) | r <- rest]
                     )
    it "runs every mutation of a group whose first mutation a test covers" $
      forAllValid $ \(first, rest) -> do
        let test = TestId (("test", 0) :| [])
        let covered = first {augmentedMutationRecordCoveringTests = Map.singleton "suite" [test]}
        planGroup (covered : rest) `shouldBe` map StepRun (covered : rest)

  describe "reportSkipCause" $ do
    it "skips nothing after a killed mutation" $
      forAllValid $ \record ->
        reportSkipCause (mutationRunReportOf [MutationGroupReport [OutcomeKilled record]]) `shouldBe` Nothing
    it "skips the rest of a group after a survivor, for that survivor" $
      forAllValid $ \survived ->
        reportSkipCause (mutationRunReportOf [MutationGroupReport [OutcomeSurvived survived]])
          `shouldBe` Just (augmentedMutationRecordId (survivedMutationRecord survived))
    it "skips the rest of a group after an uncovered mutation, for that mutation" $
      forAllValid $ \uncovered ->
        reportSkipCause (mutationRunReportOf [MutationGroupReport [OutcomeUncovered uncovered]])
          `shouldBe` Just (augmentedMutationRecordId (uncoveredMutationRecord uncovered))
    it "skips the rest of a group after a skipped mutation, for the same cause" $
      forAllValid $ \skipped ->
        reportSkipCause (mutationRunReportOf [MutationGroupReport [OutcomeSkipped skipped]])
          `shouldBe` Just (skippedMutationCause skipped)

  describe "verdictName" $
    it "is what a report calls the outcome" $
      forAllValid $ \outcome ->
        case Aeson.toJSON outcome of
          Aeson.Object o ->
            KeyMap.lookup "outcome" o `shouldBe` Just (Aeson.String (verdictName (outcomeVerdict outcome)))
          other -> expectationFailure (show other)

  describe "aggregateVerdicts" $ do
    it "calls a mutation that no spec gave a verdict uncovered" $
      aggregateVerdicts [MutationId ["M", "1"]] []
        `shouldBe` Map.singleton (MutationId ["M", "1"]) VerdictUncovered
    it "takes the verdict that says the most about the tests" $
      aggregateVerdicts
        [MutationId ["M", "1"], MutationId ["M", "2"]]
        [ VerdictEntry (MutationId ["M", "1"]) VerdictUncovered,
          VerdictEntry (MutationId ["M", "1"]) VerdictKilled,
          VerdictEntry (MutationId ["M", "1"]) VerdictSurvived,
          VerdictEntry (MutationId ["M", "2"]) VerdictUncovered,
          VerdictEntry (MutationId ["M", "2"]) VerdictSkipped
        ]
        `shouldBe` Map.fromList
          [ (MutationId ["M", "1"], VerdictKilled),
            (MutationId ["M", "2"], VerdictSkipped)
          ]
    it "leaves out verdicts of mutations that no manifest has" $
      aggregateVerdicts [] [VerdictEntry (MutationId ["M", "1"]) VerdictKilled]
        `shouldBe` Map.empty
