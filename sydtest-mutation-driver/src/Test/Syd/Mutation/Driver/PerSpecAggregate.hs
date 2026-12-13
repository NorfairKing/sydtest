{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

-- | The @per-spec-aggregate@ subcommand: one outcome per mutation from the
-- reports of a mutation check that was split per spec module.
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
  )
where

import Autodocodec (encodeJSONViaCodec)
import Control.Monad (filterM)
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Lazy.Char8 as LB8
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Path
import Path.IO (doesFileExist, ensureDir)
import Test.Syd.Mutation.AugmentedManifest
  ( AugmentedMutationRecord (..),
    ControlFailedMutation (..),
    MutationGroupReport (..),
    MutationOutcome (..),
    MutationRunReport (..),
    SkippedMutation (..),
    SurvivedMutation (..),
    TimedOutMutation (..),
    UncoveredMutation (..),
    readMutationRunReport,
  )
import Test.Syd.Mutation.Driver.OptParse (PerSpecAggregateSettings (..))
import Test.Syd.Mutation.Manifest (MutationGroup (..), MutationManifest (..), MutationRecord (..), readManifestDir)
import Test.Syd.Mutation.Runtime (MutationId, renderMutationId)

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

-- | One outcome for each of the given mutations, from every report that ran
-- it, and uncovered for a mutation that no report mentions: no spec imports
-- its module.
aggregateOutcomes :: Set MutationId -> [MutationRunReport] -> Map MutationId AggregateOutcome
aggregateOutcomes allIds reports =
  let reached =
        Map.fromListWith
          mostDecisive
          [ (outcomeMutationId o, aggregateOutcomeOf o)
          | report <- reports,
            MutationGroupReport outcomes <- mutationRunReportGroups report,
            o <- outcomes
          ]
   in Map.fromSet (\i -> fromMaybe AggregateUncovered (Map.lookup i reached)) allIds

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

-- | Read every manifest and every report, and write @outcomes.json@ and
-- @tallies.json@.
-- A report directory without a report is that of a spec that reaches none of
-- the library's modules, which ran nothing.
runPerSpecAggregate :: PerSpecAggregateSettings -> IO ()
runPerSpecAggregate PerSpecAggregateSettings {..} = do
  manifests <- mapM readManifestDir perSpecAggregateSettingManifests
  let allIds = Set.fromList [mutRecId r | MutationManifest groups <- manifests, MutationGroup rs <- groups, r <- rs]
  reportDirs <- filterM (\dir -> doesFileExist (dir </> [relfile|report.json|])) perSpecAggregateSettingReports
  reports <- mapM readMutationRunReport reportDirs
  let outcomes = aggregateOutcomes allIds reports
  let tallies = talliesJSON (outcomeTallies outcomes)
  ensureDir perSpecAggregateSettingOutDir
  LB.writeFile (fromAbsFile (perSpecAggregateSettingOutDir </> [relfile|outcomes.json|])) (outcomesJSON outcomes)
  LB.writeFile (fromAbsFile (perSpecAggregateSettingOutDir </> [relfile|tallies.json|])) tallies
  LB8.putStrLn tallies
