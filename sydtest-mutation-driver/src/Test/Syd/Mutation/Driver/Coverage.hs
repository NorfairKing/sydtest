{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Parent-side runner for the coverage phase of mutation testing.
--
-- For each declared suite the driver invokes this runner once: it asks
-- the suite executable to enumerate its leaf tests, then spawns one
-- coverage child per test concurrently to collect coverage maps, and
-- merges the results into @manifest-augmented.json@.
module Test.Syd.Mutation.Driver.Coverage
  ( runCoverageMode,
    MutationBudgetPolicy (..),
    defaultMutationBudgetPolicy,
    mutationBudgetMicros,
    measureChildStartupMicros,
    childStartupMutationId,
    childStartupTestId,
    annotateRecord,
    controlCoveringTests,
    controlCoveringTestLimit,
  )
where

import Control.Concurrent (newQSem, signalQSem, waitQSem)
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (bracket_)
import qualified Control.Exception as Exception
import qualified Data.ByteString.Lazy as LB
import Data.Foldable (for_)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8Lenient)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (getNumCapabilities)
import Path
import Path.IO (withSystemTempDir)
import System.Exit (ExitCode (..), die, exitWith)
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, stderr)
import System.Process.Typed (nullStream, proc, readProcessStdout_, runProcess, setStderr, setStdout)
import Test.Syd.Mutation.AugmentedManifest
  ( AugmentedManifest (..),
    AugmentedMutationGroup (..),
    AugmentedMutationRecord (..),
    fromMutationRecord,
    mergeAugmentedManifests,
    readAugmentedManifestFileIfExists,
    writeAugmentedManifestFile,
  )
import Test.Syd.Mutation.Driver.ChildRts (acceptedChildRtsFlags, childCapabilitiesRtsFlags, withChildRtsFlags)
import Test.Syd.Mutation.Driver.Mutate (startProcessAndWait)
import Test.Syd.Mutation.Driver.OptParse (ChildCapabilities)
import Test.Syd.Mutation.Manifest
  ( MutationGroup (..),
    MutationKeyCollision (..),
    MutationManifest (..),
    MutationRecord (..),
    controlOperatorName,
    isControlOperator,
    mutationKeyIndex,
    readManifestDir,
  )
import Test.Syd.Mutation.Runtime (MutationId (..), MutationKey, mutationKey, renderMutationId)
import Test.Syd.Mutation.TestBaselineMap
  ( TestBaselineMap (..),
    readTestBaselineMapDirIfExists,
    readTestBaselineMapFile,
    writeTestBaselineMapDir,
  )
import Test.Syd.Mutation.TestCoverageMap (TestCoverageMap (..), readTestCoverageMapFile)
import Test.Syd.Mutation.TestId (TestId (..), parseTestIdFilterArg, renderTestId)
import Test.Syd.MutationMode.Common
  ( CoverageFailFast (..),
    CoverageProgressEvent (..),
    CoverageProgressPhase (..),
    CoverageProgressSkipReason (..),
    CoverageProgressTestEvent (..),
    diffMonotonicMicros,
    renderCoverageProgressEvent,
    retryingIO,
  )
import Text.Colour (TerminalCapabilities (..), chunk, fore, hPutChunksUtf8With, red, unlinesChunks, yellow)

-- | Parent process: enumerate leaf tests by asking the suite executable
-- to list them, spawn one coverage child per test (up to @coverageJobs@
-- concurrently), merge the resulting 'TestCoverageMap's, and write or
-- merge into @manifest-augmented.json@.
--
-- When @manifest-augmented.json@ already exists (from a prior suite's
-- coverage pass), this run's results are merged in so that multiple
-- suites can be run sequentially.
runCoverageMode ::
  -- | Whether to abort the coverage run on a baseline test failure.
  Bool ->
  -- | Mutation manifest directories.
  [Path Abs Dir] ->
  -- | Augmented-manifest directory.
  Path Abs Dir ->
  -- | Maximum coverage-child concurrency.  'Nothing' means
  -- 'getNumCapabilities'.
  Maybe Word ->
  -- | Retry budget for a failing coverage child.
  Word ->
  -- | How many capabilities each coverage child starts with.
  ChildCapabilities ->
  -- | Name of this suite (used as the covering-tests key).
  Text ->
  -- | Path to the suite executable to invoke as a coverage child.
  Path Abs File ->
  IO ()
runCoverageMode failFast manifestDirs augDir coverageJobs coverageRetry childCapabilities suiteName childExe = do
  -- LineBuffering on stderr so our writes hit the fd at line boundaries,
  -- not when the buffer happens to fill. Coverage children inherit this
  -- fd and write to it directly (bypassing our Handle's MVar lock); if
  -- our own bytes sit in a block buffer waiting to be flushed, they can
  -- interleave with whatever the children write in the meantime.
  hSetBuffering stderr LineBuffering
  allRecords@(MutationManifest groups) <- mconcat <$> mapM readManifestDir manifestDirs
  let writeEmptyAugmented = do
        existing <- readAugmentedManifestFileIfExists augDir
        writeAugmentedManifestFile augDir (fromMaybe (AugmentedManifest []) existing)
        -- Keep baseline.json present (possibly empty) so the union step and the
        -- mutation child always find a file to read.
        mergeBaselineIntoDir mempty
  if all (\(MutationGroup rs) -> null rs) groups
    then do
      emitCoverageEvent (CoverageProgressSkipped CoverageSkipNoMutations)
      writeEmptyAugmented
    else do
      -- Before any child runs, because a collision makes the run meaningless.
      keyIndex <- case mutationKeyIndex mutationKey allRecords of
        Right index -> pure index
        Left collision -> die (renderMutationKeyCollision collision)
      for_ (Map.lookup (mutationKey childStartupMutationId) keyIndex) $ \site ->
        die $
          renderMutationKeyCollision
            MutationKeyCollision
              { mutationKeyCollisionFirst = site,
                mutationKeyCollisionSecond = childStartupMutationId
              }
      rtsFlags <- acceptedChildRtsFlags suiteName Nothing childExe (childCapabilitiesRtsFlags childCapabilities)
      leafIds <- listSuiteTestIds rtsFlags childExe
      let total = length leafIds
      if total == 0
        then do
          emitCoverageEvent (CoverageProgressSkipped CoverageSkipNoTests)
          writeEmptyAugmented
        else do
          n <- case coverageJobs of
            Just j | j > 0 -> pure (fromIntegral j)
            _ -> getNumCapabilities
          sem <- newQSem n
          -- A coverage child that observes a test failure (and was
          -- launched with --mutation-fail-fast) throws 'CoverageFailFast'
          -- from its worker thread.  'mapConcurrently' cancels the
          -- remaining workers and re-raises the exception, which we
          -- catch here so we can exit non-zero rather than crashing.
          childResults <-
            Exception.handle (\CoverageFailFast -> hFlush stderr >> exitWith (ExitFailure 1)) $
              mapConcurrently
                (runCoverageChild rtsFlags sem total)
                (zip [1 :: Int ..] leafIds)
          let (coverageMaps, baselineMaps) = unzip childResults
              TestCoverageMap coverageMap = mconcat coverageMaps
              TestBaselineMap baselineMap = mconcat baselineMaps
              mutationCoverage = invertCoverageMap (Map.map (keysToIds keyIndex) coverageMap)
          startupMicros <- measureChildStartupMicros childStartupLimitMicros rtsFlags suiteName childExe
          let newAugmented = buildAugmentedManifest startupMicros mutationCoverage baselineMap allRecords
          existing <- readAugmentedManifestFileIfExists augDir
          let augmented = case existing of
                Nothing -> newAugmented
                Just prev -> mergeAugmentedManifests prev newAugmented
          writeAugmentedManifestFile augDir augmented
          -- Persist the per-test baselines next to the manifest, accumulated
          -- across suites (slowest time wins), so the mutation child can order
          -- covering tests cheapest-first.
          mergeBaselineIntoDir (mconcat baselineMaps)
  where
    mergeBaselineIntoDir :: TestBaselineMap -> IO ()
    mergeBaselineIntoDir newBaseline = do
      existing <- readTestBaselineMapDirIfExists augDir
      writeTestBaselineMapDir augDir (fromMaybe mempty existing <> newBaseline)

    runCoverageChild rtsFlags sem total (i, tid) =
      bracket_ (waitQSem sem) (signalQSem sem) $ do
        emitCoverageEvent $
          CoverageProgressTest
            CoverageProgressTestEvent
              { coverageProgressIndex = i,
                coverageProgressTotal = total,
                coverageProgressTestId = tid,
                coverageProgressTestPhase = CoverageProgressStarting
              }
        result <- runCoverageChildAttempt rtsFlags tid coverageRetry
        let TestCoverageMap m = fst result
            covered = fromMaybe Set.empty (Map.lookup tid m)
        emitCoverageEvent $
          CoverageProgressTest
            CoverageProgressTestEvent
              { coverageProgressIndex = i,
                coverageProgressTotal = total,
                coverageProgressTestId = tid,
                coverageProgressTestPhase = CoverageProgressDone (Set.size covered)
              }
        pure result

    runCoverageChildAttempt rtsFlags tid retriesLeft = do
      result <- retryingIO retriesLeft (logCoverageRetry tid) (runOneCoverageChild rtsFlags tid)
      case result of
        Right v -> pure v
        Left reason ->
          fail $
            "coverage child for "
              ++ T.unpack (renderTestId tid)
              ++ ": "
              ++ reason

    -- One coverage-child attempt: returns @Left reason@ on transient
    -- failure (non-zero exit or unreadable output), @Right (cov, base)@
    -- on success.
    --
    -- Exit code 2 is reserved by the coverage child to mean "the test
    -- itself failed under fail-fast" — that is not a transient failure,
    -- so we throw 'CoverageFailFast' to abort the run without retrying.
    runOneCoverageChild rtsFlags tid =
      withSystemTempDir "coverage-child" $ \tmpDir -> do
        let outputFile = fromAbsFile (tmpDir </> [relfile|coverage.json|])
            baselineFile = fromAbsFile (tmpDir </> [relfile|baseline.json|])
            failFastArg =
              if failFast
                then "--mutation-fail-fast"
                else "--no-mutation-fail-fast"
            args =
              [ "--mutation-coverage-one",
                T.unpack (renderTestId tid),
                "--mutation-coverage-output",
                outputFile,
                "--mutation-coverage-baseline-output",
                baselineFile,
                failFastArg,
                "--mutation-suite-name",
                T.unpack suiteName
              ]
            childProc = proc (fromAbsFile childExe) (withChildRtsFlags rtsFlags args)
        ec <- runProcess childProc
        case ec of
          ExitFailure 2 | failFast -> do
            hPutChunksUtf8With With8BitColours stderr $
              unlinesChunks
                [ [ fore red (chunk "coverage: test failed during baseline run for "),
                    chunk (renderTestId tid),
                    chunk " — aborting (fail-fast)"
                  ]
                ]
            Exception.throwIO CoverageFailFast
          ExitFailure code -> pure $ Left ("exited with code " ++ show code)
          ExitSuccess -> do
            eMap <- readTestCoverageMapFile outputFile
            case eMap of
              Left err -> pure $ Left ("unreadable coverage map: " ++ err)
              Right coverageMap -> do
                eBaseline <- readTestBaselineMapFile baselineFile
                case eBaseline of
                  Left err -> pure $ Left ("unreadable baseline map: " ++ err)
                  Right baselineMap -> pure $ Right (coverageMap, baselineMap)

    logCoverageRetry tid reason retriesAfter =
      hPutChunksUtf8With With8BitColours stderr $
        unlinesChunks
          [ [ fore yellow (chunk "coverage: retrying "),
              chunk (renderTestId tid),
              chunk " (",
              chunk (T.pack reason),
              chunk ", ",
              chunk (T.pack (show retriesAfter)),
              chunk " retr",
              chunk (if retriesAfter == 1 then "y" else "ies"),
              chunk " left)"
            ]
          ]

    buildAugmentedManifest startupMicros mutationCoverage baselineMap (MutationManifest mgroups) =
      AugmentedManifest
        [ AugmentedMutationGroup augmented
        | MutationGroup recs <- mgroups,
          let augmented = concatMap (annotateRecord defaultMutationBudgetPolicy suiteName startupMicros mutationCoverage baselineMap) recs,
          not (null augmented)
        ]

-- | How the budget of a mutation's child follows from what its covering tests
-- cost on their own.
data MutationBudgetPolicy = MutationBudgetPolicy
  { -- | The least a child gets on top of its startup, however fast its
    -- covering tests are.
    mutationBudgetPolicyFloorMicros :: !Word,
    -- | How many times the sum of its covering tests' baselines a child gets
    -- on top of its startup.
    mutationBudgetPolicyBaselineMultiplier :: !Word
  }
  deriving (Show, Eq)

-- | The policy the coverage phase budgets every mutation with.
--
-- Lowering either of these shortens the run of a mutation that never finishes,
-- and shrinks the margin a slow machine has before a mutation that would
-- finish is scored as a kill; see [ref:TimeoutIsAKill].
--
-- The floor is what protects a mutation whose tests are fast.
-- Under heavy load such a child is slowed by far more than its baselines
-- suggest, in its tests rather than in starting up, and a multiple of a
-- baseline of milliseconds leaves no room for that.
-- Controls show whether the floor is high enough: a control that overruns
-- under load was scored as a kill with nothing wrong.
defaultMutationBudgetPolicy :: MutationBudgetPolicy
defaultMutationBudgetPolicy =
  MutationBudgetPolicy
    { mutationBudgetPolicyFloorMicros = 5_000_000,
      mutationBudgetPolicyBaselineMultiplier = 10
    }

-- | The budget of a mutation's child, given how long a child of its suite takes
-- to start and the sum of its covering tests' baselines.
--
-- The startup is added rather than left to the floor or the multiplier,
-- because a baseline is measured inside a child that has already started, and
-- what starting costs depends on the suite rather than on the tests.
mutationBudgetMicros :: MutationBudgetPolicy -> Word -> Word -> Word
mutationBudgetMicros policy startupMicros coveringBaselineSum =
  startupMicros
    + max
      (mutationBudgetPolicyFloorMicros policy)
      (mutationBudgetPolicyBaselineMultiplier policy * coveringBaselineSum)

-- | How long a mutation child of the given suite takes when it runs no test:
-- starting the process, defining the spec forest, and reading its task.
--
-- The slowest of a few runs, so that one lucky start does not set it.
-- A slow start only lengthens budgets, which costs time on a mutation that
-- never finishes, while a fast one shortens them, which risks scoring a
-- mutation that would finish as a kill.
--
-- The child has 'childStartupMutationId' active rather than one of the
-- suite's mutations, because a mutation in code that runs while the spec
-- forest is defined can make a child loop or fail before it runs any test.
--
-- A run that does not finish within the given limit started at least that
-- slowly, so the limit stands in for the startup.
--
-- How a run exits says nothing: sydtest fails a run in which no test ran, so
-- a child that started fine exits non-zero just like one that crashed.
-- A child that crashes quickly would make the startup misleadingly short, but
-- with no mutation active it runs the same code that the coverage phase has
-- just run once per test, so it would have to crash in all of the runs, and
-- only there.
measureChildStartupMicros ::
  -- | How long one run may take.
  Word ->
  -- | The capability flags the suite's children start with.
  [String] ->
  Text ->
  Path Abs File ->
  IO Word
measureChildStartupMicros limitMicros rtsFlags suiteName childExe =
  withSystemTempDir "child-startup" $ \tmpDir -> do
    let taskDir = tmpDir </> [reldir|augmented|]
    writeAugmentedManifestFile taskDir (AugmentedManifest [AugmentedMutationGroup [childStartupTask suiteName]])
    let args =
          [ "--mutation-one",
            renderMutationId childStartupMutationId,
            "--mutation-augmented-manifest-dir",
            fromAbsDir taskDir,
            "--mutation-suite-name",
            T.unpack suiteName
          ]
    let childProc = setStdout nullStream $ setStderr nullStream $ proc (fromAbsFile childExe) (withChildRtsFlags rtsFlags args)
    let measureOnce :: IO (Maybe Word)
        measureOnce = do
          startTime <- getMonotonicTimeNSec
          result <- startProcessAndWait childProc limitMicros
          endTime <- getMonotonicTimeNSec
          pure $ case result of
            Left () -> Nothing
            Right _ -> Just (diffMonotonicMicros endTime startTime)
    let measureSlowest :: Word -> Word -> IO (Maybe Word)
        measureSlowest runsLeft slowest
          | runsLeft == 0 = pure (Just slowest)
          | otherwise =
              measureOnce >>= \case
                Nothing -> pure Nothing
                Just duration -> measureSlowest (runsLeft - 1) (max slowest duration)
    measureSlowest 3 0 >>= \case
      Just slowest -> pure slowest
      Nothing -> do
        hPutChunksUtf8With With8BitColours stderr $
          unlinesChunks
            [ [ fore yellow (chunk "coverage: a child of "),
                chunk suiteName,
                fore yellow (chunk " did not start within "),
                chunk (T.pack (show limitMicros)),
                fore yellow (chunk " microseconds, so its mutations are budgeted as though it takes that long")
              ]
            ]
        pure limitMicros

-- | How long one run of 'measureChildStartupMicros' may take in the coverage
-- phase.
--
-- Only a hang should reach it, since the coverage phase has by then started a
-- child of the suite for each of its tests.
-- It also stands in for the startup when a run reaches it, so it is generous
-- rather than tight.
childStartupLimitMicros :: Word
childStartupLimitMicros = 60_000_000

-- | The task of a child that measures how long the suite takes to start.
childStartupTask :: Text -> AugmentedMutationRecord
childStartupTask suiteName =
  AugmentedMutationRecord
    { augmentedMutationRecordId = childStartupMutationId,
      augmentedMutationRecordOperator = controlOperatorName,
      augmentedMutationRecordOriginal = "no-op",
      augmentedMutationRecordReplacement = "no-op",
      augmentedMutationRecordModule = "",
      augmentedMutationRecordLine = 0,
      augmentedMutationRecordEndLine = 0,
      augmentedMutationRecordColStart = 0,
      augmentedMutationRecordColEnd = 0,
      augmentedMutationRecordSourceFile = Nothing,
      augmentedMutationRecordSourceLines = [],
      augmentedMutationRecordMutatedLines = [],
      augmentedMutationRecordContextBefore = [],
      augmentedMutationRecordContextAfter = [],
      augmentedMutationRecordCoveringTests = Map.singleton suiteName [childStartupTestId],
      augmentedMutationRecordTimeoutMicros = childStartupLimitMicros,
      augmentedMutationRecordBinding = Nothing,
      augmentedMutationRecordMitigation = Nothing
    }

-- | A mutation that no site has, so a child with only this one active runs
-- the suite's code unchanged.
--
-- The plugin's ids start with a module name, which cannot contain a dash, so
-- no site has this id.
-- A site could still share its key, which 'runCoverageMode' refuses.
childStartupMutationId :: MutationId
childStartupMutationId = MutationId ["sydtest-mutation-driver", "child-startup"]

-- | A covering test that no suite has, so a child given only this one runs
-- none of its tests.
-- A child given no covering tests at all would run all of them instead.
childStartupTestId :: TestId
childStartupTestId = TestId (pure ("sydtest-mutation-driver: no test has this name", 0))

-- | How many covering tests a control mutation is checked against.
--
-- A control is expected to survive, so its child cannot stop at a kill: it
-- runs every covering test it is given, which makes an unbounded control the
-- most expensive mutation in a run.  What it is for is noticing a suite that
-- cannot be relied on, which the number of controls answers rather than the
-- number of tests each one runs.
controlCoveringTestLimit :: Int
controlCoveringTestLimit = 10

-- | Which of a control's covering tests it is checked against.
--
-- Not the cheapest of them: the fastest tests are the least likely to be the
-- ones a suite cannot be relied on for, so taking those every time would aim
-- the canary away from what it is watching for.  A window starting where the
-- mutation's own id lands takes a different few for each control, so a run
-- samples the covering sets across them rather than the same corner of each.
--
-- Which few follows from the id alone, so the manifest a coverage run writes,
-- and the verdicts a mutation run reaches from it, stay the same on a rerun.
controlCoveringTests :: MutationId -> [TestId] -> [TestId]
controlCoveringTests mid tests =
  let total = length tests
      offset = sum (map fromEnum (renderMutationId mid)) `mod` max 1 total
   in take (min controlCoveringTestLimit total) (drop offset (cycle tests))

-- | Annotate one mutation record with the tests that cover it and the budget
-- its child gets.
--
-- A control keeps only 'controlCoveringTestLimit' of its covering tests, so its
-- budget shrinks with them.
annotateRecord ::
  MutationBudgetPolicy ->
  -- | The name of the suite whose coverage this is.
  Text ->
  -- | How long a child of this suite takes to run no test, see
  -- 'measureChildStartupMicros'.
  Word ->
  -- | Which tests cover each mutation.
  Map.Map MutationId (Set.Set TestId) ->
  -- | What each test cost on its own.
  Map.Map TestId Word ->
  MutationRecord ->
  [AugmentedMutationRecord]
annotateRecord policy suiteName startupMicros mutationCoverage baselineMap rec =
  let costOf t = Map.findWithDefault 0 t baselineMap
      allCoveringTests =
        Set.toList $
          Map.findWithDefault Set.empty (mutRecId rec) mutationCoverage
      coveringTests
        | isControlOperator (mutRecOperator rec) =
            controlCoveringTests (mutRecId rec) allCoveringTests
        | otherwise = allCoveringTests
      -- A test with no recorded baseline contributes nothing, and the floor
      -- still applies.
      coveringBaselineSum :: Word
      coveringBaselineSum = sum (map costOf coveringTests)
      timeoutMicros = mutationBudgetMicros policy startupMicros coveringBaselineSum
      annotated =
        rec
          { mutRecCoveringTests =
              Just $ Map.singleton suiteName coveringTests
          }
   in case fromMutationRecord annotated of
        Nothing -> []
        Just r ->
          [r {augmentedMutationRecordTimeoutMicros = timeoutMicros}]

emitCoverageEvent :: CoverageProgressEvent -> IO ()
emitCoverageEvent ev =
  hPutChunksUtf8With With8BitColours stderr (unlinesChunks (renderCoverageProgressEvent ev))

-- | Ask the suite executable to print its leaf test IDs (one per line)
-- and parse the result.  The driver uses the @--mutation-coverage-list@
-- flag for this.
listSuiteTestIds :: [String] -> Path Abs File -> IO [TestId]
listSuiteTestIds rtsFlags childExe = do
  let childProc = proc (fromAbsFile childExe) (withChildRtsFlags rtsFlags ["--mutation-coverage-list"])
  output <- readProcessStdout_ childProc
  let stripBOM t = case T.uncons t of
        Just ('\xFEFF', rest) -> rest
        _ -> t
      txt = stripBOM (decodeUtf8Lenient (LB.toStrict output))
      raw = filter (not . T.null) (T.lines txt)
  let parsed = [(line, parseTestIdFilterArg line) | line <- raw]
      bad = [line | (line, Nothing) <- parsed]
  case bad of
    [] -> pure [tid | (_, Just tid) <- parsed]
    _ ->
      fail $
        "sydtest-mutation-driver: failed to parse test ids from "
          ++ fromAbsFile childExe
          ++ "'s --mutation-coverage-list output; unparseable lines: "
          ++ show (map T.unpack bad)

-- | Invert a @'Map' 'TestId' ('Set' 'MutationId')@ to
-- @'Map' 'MutationId' ('Set' 'TestId')@.
invertCoverageMap :: Map.Map TestId (Set.Set MutationId) -> Map.Map MutationId (Set.Set TestId)
invertCoverageMap =
  Map.foldlWithKey'
    ( \acc tid mids ->
        Set.foldl'
          (\a mid -> Map.insertWith Set.union mid (Set.singleton tid) a)
          acc
          mids
    )
    Map.empty

-- | The ids of the covered keys.
--
-- A key with no id in the manifests belongs to a library that was
-- instrumented but not handed to this run, so it is dropped, as its id would
-- have been.
keysToIds :: Map.Map MutationKey MutationId -> Set.Set MutationKey -> Set.Set MutationId
keysToIds keyIndex =
  Set.fromList . mapMaybe (`Map.lookup` keyIndex) . Set.toList

renderMutationKeyCollision :: MutationKeyCollision -> String
renderMutationKeyCollision MutationKeyCollision {mutationKeyCollisionFirst, mutationKeyCollisionSecond} =
  unlines
    [ "sydtest-mutation-driver: two mutations share a key, so neither could be told apart from the other at runtime:",
      "  " ++ renderMutationId mutationKeyCollisionFirst,
      "  " ++ renderMutationId mutationKeyCollisionSecond,
      "Disable one of them to run."
    ]
