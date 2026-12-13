{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.Syd.Mutation.Driver.PerSpecAggregateSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Syd
import Test.Syd.Mutation.AugmentedManifest
  ( AugmentedMutationRecord (..),
    ControlTally (..),
    MutationGroupReport (..),
    MutationOutcome (..),
    MutationRunReport (..),
    MutationTally (..),
    SurvivedMutation (..),
  )
import Test.Syd.Mutation.Driver.AssertScore (AssertScoreResult (..))
import Test.Syd.Mutation.Driver.Gen ()
import Test.Syd.Mutation.Driver.PerSpecAggregate
import Test.Syd.Mutation.Driver.PerSpecPlan (BuildPlan (..), ClosurePlan (..), NothingToBuild (..))
import Test.Syd.Mutation.Runtime (MutationId (..))
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "AggregateOutcome" $
    genValidSpec @AggregateOutcome

  describe "aggregateOutcomeText" $
    it "is the name the run report gives the outcome" $
      forAllValid $ \outcome ->
        case Aeson.toJSON (outcome :: MutationOutcome) of
          Aeson.Object o ->
            KeyMap.lookup "outcome" o `shouldBe` Just (Aeson.String (aggregateOutcomeText (aggregateOutcomeOf outcome)))
          v -> expectationFailure (unwords ["Not an object:", show v])

  describe "mostDecisive" $ do
    it "is commutative" $
      forAllValid $ \a ->
        forAllValid $ \b ->
          mostDecisive a b `shouldBe` mostDecisive b a
    it "is associative" $
      forAllValid $ \a ->
        forAllValid $ \b ->
          forAllValid $ \c ->
            mostDecisive a (mostDecisive b c) `shouldBe` mostDecisive (mostDecisive a b) c
    it "is idempotent" $
      forAllValid $ \a ->
        mostDecisive a a `shouldBe` a
    it "gives a failed control over anything else" $
      forAllValid $ \a ->
        mostDecisive AggregateControlFailed a `shouldBe` AggregateControlFailed
    it "gives a kill over a survivor" $
      mostDecisive AggregateSurvived AggregateKilled `shouldBe` AggregateKilled
    it "gives anything over uncovered" $
      forAllValid $ \a ->
        mostDecisive AggregateUncovered a `shouldBe` a

  describe "aggregateOutcomes" $ do
    it "has an outcome for exactly the given mutations" $
      forAllValid $ \groups ->
        forAllValid $ \reports ->
          Map.keysSet (aggregateOutcomes groups reports) `shouldBe` Set.fromList (concat groups)
    it "combines the specs' outcomes, and makes a mutation that no spec ran uncovered" $
      aggregateOutcomes
        [[mutationA], [mutationB], [mutationC]]
        [ reportOf [OutcomeKilled (recordOf mutationA), OutcomeSurvived (SurvivedMutation (recordOf mutationB) Nothing)],
          reportOf [OutcomeSurvived (SurvivedMutation (recordOf mutationA) Nothing)]
        ]
        `shouldBe` Map.fromList
          [ (mutationA, AggregateKilled),
            (mutationB, AggregateSurvived),
            (mutationC, AggregateUncovered)
          ]
    it "runs on through a group when another spec kills what one spec does not, as the whole suite would" $
      aggregateOutcomes
        [[mutationA, mutationB]]
        [ reportOf [OutcomeSurvived (SurvivedMutation (recordOf mutationA) Nothing), OutcomeKilled (recordOf mutationB)],
          reportOf [OutcomeKilled (recordOf mutationA), OutcomeSurvived (SurvivedMutation (recordOf mutationB) Nothing)]
        ]
        `shouldBe` Map.fromList
          [ (mutationA, AggregateKilled),
            (mutationB, AggregateKilled)
          ]
    it "skips the rest of a group after a survivor, as the unsplit run does" $
      aggregateOutcomes
        [[mutationA, mutationB]]
        [reportOf [OutcomeSurvived (SurvivedMutation (recordOf mutationA) Nothing), OutcomeKilled (recordOf mutationB)]]
        `shouldBe` Map.fromList
          [ (mutationA, AggregateSurvived),
            (mutationB, AggregateSkipped)
          ]
    it "skips the rest of a group after an uncovered mutation, as the unsplit run does" $
      aggregateOutcomes
        [[mutationC, mutationA]]
        [reportOf [OutcomeKilled (recordOf mutationA)]]
        `shouldBe` Map.fromList
          [ (mutationC, AggregateUncovered),
            (mutationA, AggregateSkipped)
          ]

  describe "outcomesJSON" $
    it "renders each mutation's outcome by its id" $
      pureGoldenLazyByteStringFile
        "test_resources/per-spec-aggregate/outcomes.json"
        ( outcomesJSON
            ( Map.fromList
                [ (mutationA, AggregateKilled),
                  (mutationB, AggregateControlPassed),
                  (mutationC, AggregateUncovered)
                ]
            )
        )

  describe "talliesJSON" $
    it "renders how many mutations had each outcome" $
      pureGoldenLazyByteStringFile
        "test_resources/per-spec-aggregate/tallies.json"
        ( talliesJSON
            ( outcomeTallies
                ( Map.fromList
                    [ (mutationA, AggregateKilled),
                      (mutationB, AggregateKilled),
                      (mutationC, AggregateControlPassed)
                    ]
                )
            )
        )

  describe "aggregateTallies" $
    it "counts a mutation that timed out as killed, as the unsplit check does" $
      aggregateTallies
        ( Map.fromList
            [ (mutationA, AggregateTimedOut),
              (mutationB, AggregateControlPassed),
              (mutationC, AggregateUncovered)
            ]
        )
        `shouldBe` ( MutationTally
                       { mutationTallyKilled = 1,
                         mutationTallySurvived = 0,
                         mutationTallyTimedOut = 1,
                         mutationTallyUncovered = 1,
                         mutationTallySkipped = 0
                       },
                     ControlTally
                       { controlTallyPassed = 1,
                         controlTallyFailed = 0
                       }
                   )

  describe "aggregateGate" $ do
    it "passes when every mutation is killed and every control passed" $
      assertScoreFailed (aggregateGate True (Map.fromList [(mutationA, AggregateKilled), (mutationB, AggregateControlPassed)]))
        `shouldBe` False
    it "passes a mutation that timed out" $
      assertScoreFailed (aggregateGate True (Map.fromList [(mutationA, AggregateTimedOut)]))
        `shouldBe` False
    it "fails on a survivor" $
      assertScoreFailed (aggregateGate True (Map.fromList [(mutationA, AggregateSurvived), (mutationB, AggregateKilled)]))
        `shouldBe` True
    it "fails on a failed control" $
      assertScoreFailed (aggregateGate True (Map.fromList [(mutationB, AggregateControlFailed)]))
        `shouldBe` True
    it "fails on an uncovered mutation when asked to" $
      assertScoreFailed (aggregateGate True (Map.fromList [(mutationC, AggregateUncovered)]))
        `shouldBe` True
    it "passes an uncovered mutation when not asked to fail on one" $
      assertScoreFailed (aggregateGate False (Map.fromList [(mutationC, AggregateUncovered)]))
        `shouldBe` False

  describe "expectReport" $ do
    let buildPlan = ClosureBuild BuildPlan {buildPlanUnits = [], buildPlanExecutable = Nothing}
    it "reads the report of a spec with something to build" $
      expectReport buildPlan ReportPresent `shouldBe` Right ReadReport
    it "fails when a spec with something to build has no report, rather than make its mutations uncovered" $
      expectReport buildPlan ReportAbsent `shouldBe` Left "The spec has something to build, but no report."
    it "reads nothing for a spec with nothing to build" $
      expectReport (ClosureNothingToBuild ReachesNoLibraryModule) ReportAbsent `shouldBe` Right NoReportToRead
    it "fails when a spec with nothing to build has a report" $
      expectReport (ClosureNothingToBuild NotASpecOfTheSuite) ReportPresent
        `shouldBe` Left "The spec has nothing to build (NotASpecOfTheSuite), but has a report."

mutationA :: MutationId
mutationA = MutationId ["Example.Lib", "1", "BoolNot"]

mutationB :: MutationId
mutationB = MutationId ["Example.Lib", "2", "Control"]

mutationC :: MutationId
mutationC = MutationId ["Example.UntestedLib", "1", "BoolNot"]

reportOf :: [MutationOutcome] -> MutationRunReport
reportOf outcomes =
  MutationRunReport
    { mutationRunReportMutations =
        MutationTally
          { mutationTallyKilled = 0,
            mutationTallySurvived = 0,
            mutationTallyTimedOut = 0,
            mutationTallyUncovered = 0,
            mutationTallySkipped = 0
          },
      mutationRunReportControls =
        ControlTally
          { controlTallyPassed = 0,
            controlTallyFailed = 0
          },
      mutationRunReportGroups = [MutationGroupReport outcomes]
    }

recordOf :: MutationId -> AugmentedMutationRecord
recordOf i =
  AugmentedMutationRecord
    { augmentedMutationRecordId = i,
      augmentedMutationRecordOperator = "BoolNot",
      augmentedMutationRecordOriginal = "True",
      augmentedMutationRecordReplacement = "False",
      augmentedMutationRecordModule = "Example.Lib",
      augmentedMutationRecordLine = 1,
      augmentedMutationRecordEndLine = 1,
      augmentedMutationRecordColStart = 1,
      augmentedMutationRecordColEnd = 5,
      augmentedMutationRecordSourceFile = Nothing,
      augmentedMutationRecordSourceLines = [],
      augmentedMutationRecordMutatedLines = [],
      augmentedMutationRecordContextBefore = [],
      augmentedMutationRecordContextAfter = [],
      augmentedMutationRecordCoveringTests = Map.empty,
      augmentedMutationRecordTimeoutMicros = 0,
      augmentedMutationRecordBinding = Nothing,
      augmentedMutationRecordMitigation = Nothing
    }
