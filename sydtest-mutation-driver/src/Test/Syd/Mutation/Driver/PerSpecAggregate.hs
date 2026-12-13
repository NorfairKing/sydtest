{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- | The @per-spec-aggregate@ subcommand: one outcome per mutation from the
-- reports of a mutation check that was split per spec module, and the same
-- pass or fail as the unsplit check.
module Test.Syd.Mutation.Driver.PerSpecAggregate
  ( runPerSpecAggregate,
    AggregateOutcome (..),
    aggregateOutcomeOf,
    aggregateOutcomeText,
    mostDecisive,
    aggregateOutcomes,
    outcomeTallies,
    outcomesJSON,
    talliesJSON,
    aggregateTallies,
    aggregateGate,
    ReportPresence (..),
    ReportExpectation (..),
    expectReport,
  )
where

import Autodocodec (encodeJSONViaCodec)
import Control.Monad (forM, when)
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Lazy.Char8 as LB8
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Path
import Path.IO (doesFileExist, ensureDir)
import System.Exit (ExitCode (..), die, exitWith)
import System.IO (stdout)
import Test.Syd.Mutation.AugmentedManifest
  ( AugmentedMutationRecord (..),
    ControlFailedMutation (..),
    ControlTally (..),
    MutationGroupReport (..),
    MutationOutcome (..),
    MutationRunReport (..),
    MutationTally (..),
    SkippedMutation (..),
    SurvivedMutation (..),
    TimedOutMutation (..),
    UncoveredMutation (..),
    readMutationRunReport,
  )
import Test.Syd.Mutation.Driver.AssertScore (AssertScoreResult (..), assertScoreResult)
import Test.Syd.Mutation.Driver.OptParse (PerSpecAggregateSettings (..), SpecReport (..))
import Test.Syd.Mutation.Driver.PerSpecPlan (ClosurePlan (..), readClosurePlan)
import Test.Syd.Mutation.Manifest (MutationGroup (..), MutationManifest (..), MutationRecord (..), readManifestDir)
import Test.Syd.Mutation.Runtime (MutationId, renderMutationId)
import Text.Colour (TerminalCapabilities (..), hPutChunksUtf8With, unlinesChunks)

-- | What a mutation's outcome was in one spec's report, without the details.
data AggregateOutcome
  = AggregateKilled
  | AggregateSurvived
  | AggregateTimedOut
  | AggregateUncovered
  | AggregateSkipped
  | AggregateControlPassed
  | AggregateControlFailed
  deriving (Show, Eq, Ord, Generic)

aggregateOutcomeOf :: MutationOutcome -> AggregateOutcome
aggregateOutcomeOf = \case
  OutcomeKilled _ -> AggregateKilled
  OutcomeSurvived _ -> AggregateSurvived
  OutcomeTimedOut _ -> AggregateTimedOut
  OutcomeUncovered _ -> AggregateUncovered
  OutcomeSkipped _ -> AggregateSkipped
  OutcomeControlPassed _ -> AggregateControlPassed
  OutcomeControlFailed _ -> AggregateControlFailed

-- | The name the run report uses for an outcome.
aggregateOutcomeText :: AggregateOutcome -> Text
aggregateOutcomeText = \case
  AggregateKilled -> "killed"
  AggregateSurvived -> "survived"
  AggregateTimedOut -> "timed_out"
  AggregateUncovered -> "uncovered"
  AggregateSkipped -> "skipped"
  AggregateControlPassed -> "control_passed"
  AggregateControlFailed -> "control_failed"

-- | Lower comes first.
--
-- A failed control comes first, because it makes the verdicts of the spec that
-- ran it unsound.
-- Otherwise the most detecting outcome wins: a mutation that any spec killed
-- is killed, because the whole suite would have killed it too.
aggregatePrecedence :: AggregateOutcome -> Word
aggregatePrecedence = \case
  AggregateControlFailed -> 0
  AggregateKilled -> 1
  AggregateTimedOut -> 2
  AggregateSurvived -> 3
  AggregateControlPassed -> 4
  AggregateSkipped -> 5
  AggregateUncovered -> 6

-- | The outcome of a mutation in two specs' reports taken together.
mostDecisive :: AggregateOutcome -> AggregateOutcome -> AggregateOutcome
mostDecisive a b =
  if aggregatePrecedence b < aggregatePrecedence a then b else a

outcomeMutationId :: MutationOutcome -> MutationId
outcomeMutationId =
  augmentedMutationRecordId . \case
    OutcomeKilled r -> r
    OutcomeSurvived s -> survivedMutationRecord s
    OutcomeTimedOut t -> timedOutMutationRecord t
    OutcomeUncovered u -> uncoveredMutationRecord u
    OutcomeSkipped s -> skippedMutationRecord s
    OutcomeControlPassed r -> r
    OutcomeControlFailed c -> controlFailedMutationRecord c

-- | One outcome for each mutation of the given groups, each in the order the
-- unsplit run tries them, decided as the unsplit run would decide it.
--
-- A mutation's outcome is the most decisive of every report that ran it, and
-- uncovered when no report did: no spec imports its module, or none of their
-- tests reaches it.
-- The unsplit run stops trying a group's mutations at the first that survives
-- or is uncovered, and reports the rest as skipped, so that is what happens
-- here to the combined outcomes.
-- That only gives the unsplit run's answer if every spec tried every mutation
-- of a group: a spec that stops after a mutation it does not kill says
-- nothing about the next, which another spec's tests may not reach but its
-- own would kill.
aggregateOutcomes :: [[MutationId]] -> [MutationRunReport] -> Map MutationId AggregateOutcome
aggregateOutcomes groups reports =
  let reached =
        Map.fromListWith
          mostDecisive
          [ (outcomeMutationId o, aggregateOutcomeOf o)
          | report <- reports,
            MutationGroupReport outcomes <- mutationRunReportGroups report,
            o <- outcomes
          ]
      combined i = fromMaybe AggregateUncovered (Map.lookup i reached)
      inGroup :: [MutationId] -> [(MutationId, AggregateOutcome)]
      inGroup = \case
        [] -> []
        i : rest ->
          let o = combined i
           in (i, o)
                : if stopsGroup o
                  then map (,AggregateSkipped) rest
                  else inGroup rest
   in Map.fromList (concatMap inGroup groups)

-- | Whether the unsplit run stops trying a group's mutations after one with
-- this outcome.
--
-- [check:all sydtest/src/Test/Syd/MutationMode/Common.hs] The unsplit run
-- decides which outcomes stop a group there; keep this the same.
stopsGroup :: AggregateOutcome -> Bool
stopsGroup = \case
  AggregateSurvived -> True
  AggregateUncovered -> True
  AggregateKilled -> False
  AggregateTimedOut -> False
  AggregateSkipped -> False
  AggregateControlPassed -> False
  AggregateControlFailed -> False

-- | How many mutations had each outcome, leaving out outcomes that none had.
outcomeTallies :: Map MutationId AggregateOutcome -> Map AggregateOutcome Word
outcomeTallies outcomes = Map.fromListWith (+) [(o, 1) | o <- Map.elems outcomes]

outcomesJSON :: Map MutationId AggregateOutcome -> LB.ByteString
outcomesJSON outcomes =
  encodeJSONViaCodec
    (Map.fromList [(T.pack (renderMutationId i), aggregateOutcomeText o) | (i, o) <- Map.toList outcomes] :: Map Text Text)

talliesJSON :: Map AggregateOutcome Word -> LB.ByteString
talliesJSON tallies =
  encodeJSONViaCodec
    (Map.fromList [(aggregateOutcomeText o, n) | (o, n) <- Map.toList tallies] :: Map Text Word)

-- | The score of the combined outcomes, counted as the unsplit check counts
-- a run's outcomes.
aggregateTallies :: Map MutationId AggregateOutcome -> (MutationTally, ControlTally)
aggregateTallies outcomes =
  let count o = fromIntegral (length (filter (== o) (Map.elems outcomes)))
   in ( MutationTally
          { -- [ref:TimeoutIsAKill]
            mutationTallyKilled = count AggregateKilled + count AggregateTimedOut,
            mutationTallySurvived = count AggregateSurvived,
            mutationTallyTimedOut = count AggregateTimedOut,
            mutationTallyUncovered = count AggregateUncovered,
            mutationTallySkipped = count AggregateSkipped
          },
        ControlTally
          { controlTallyPassed = count AggregateControlPassed,
            controlTallyFailed = count AggregateControlFailed
          }
      )

-- | Whether the combined outcomes pass, decided as the unsplit check's
-- @assert-score@ decides it for one run's report.
aggregateGate :: Bool -> Map MutationId AggregateOutcome -> AssertScoreResult
aggregateGate assertNoneUncovered outcomes =
  let (mutations, controls) = aggregateTallies outcomes
   in assertScoreResult
        assertNoneUncovered
        MutationRunReport
          { mutationRunReportMutations = mutations,
            mutationRunReportControls = controls,
            mutationRunReportGroups = []
          }

-- | Whether a spec's report directory holds a report.
data ReportPresence = ReportPresent | ReportAbsent
  deriving (Show, Eq)

-- | Whether to read a spec's report.
data ReportExpectation = ReadReport | NoReportToRead
  deriving (Show, Eq)

-- | A spec whose closure has something to build has run, so it must have a
-- report: without one, its mutations would silently count as uncovered.
-- A spec with nothing to build has not run, so it must not have one.
expectReport :: ClosurePlan -> ReportPresence -> Either String ReportExpectation
expectReport plan presence = case (plan, presence) of
  (ClosureBuild _, ReportPresent) -> Right ReadReport
  (ClosureBuild _, ReportAbsent) -> Left "The spec has something to build, but no report."
  (ClosureNothingToBuild _, ReportAbsent) -> Right NoReportToRead
  (ClosureNothingToBuild reason, ReportPresent) -> Left (concat ["The spec has nothing to build (", show reason, "), but has a report."])

-- | Read every manifest and every report, write @outcomes.json@ and
-- @tallies.json@, and fail as the unsplit check would.
runPerSpecAggregate :: PerSpecAggregateSettings -> IO ()
runPerSpecAggregate PerSpecAggregateSettings {..} = do
  manifests <- mapM readManifestDir perSpecAggregateSettingManifests
  let groups = [map mutRecId rs | MutationManifest manifestGroups <- manifests, MutationGroup rs <- manifestGroups]
  reportDirs <- fmap concat $ forM perSpecAggregateSettingSpecs $ \SpecReport {..} -> do
    plan <- readClosurePlan specReportClosure
    present <- doesFileExist (specReportDir </> [relfile|report.json|])
    case expectReport plan (if present then ReportPresent else ReportAbsent) of
      Left err -> die (unwords [fromAbsDir specReportDir ++ ":", err])
      Right ReadReport -> pure [specReportDir]
      Right NoReportToRead -> pure []
  reports <- mapM readMutationRunReport reportDirs
  let outcomes = aggregateOutcomes groups reports
  let tallies = talliesJSON (outcomeTallies outcomes)
  ensureDir perSpecAggregateSettingOutDir
  LB.writeFile (fromAbsFile (perSpecAggregateSettingOutDir </> [relfile|outcomes.json|])) (outcomesJSON outcomes)
  LB.writeFile (fromAbsFile (perSpecAggregateSettingOutDir </> [relfile|tallies.json|])) tallies
  LB8.putStrLn tallies
  when perSpecAggregateSettingAssertAllKilled $ do
    let result = aggregateGate perSpecAggregateSettingAssertNoneUncovered outcomes
    hPutChunksUtf8With With8BitColours stdout (unlinesChunks [assertScoreHeader result])
    when (assertScoreFailed result) $ exitWith (ExitFailure 1)
