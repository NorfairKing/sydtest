{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The child-process entry point invoked once per mutation when the parent
-- mutation runner spawns it.  Filters the spec to the tests that cover the
-- requested mutation, sets the mutation as active, and runs them under
-- fail-fast.
module Test.Syd.MutationMode.Single
  ( runSingleMutationMode,
    runMutationChildForest,
    mutationChildSpecForest,
    mutationChildSettings,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import GHC.Conc (setNumCapabilities)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import Test.Syd.Def
import Test.Syd.Mutation.AugmentedManifest
  ( augmentedMutationRecordCoveringTests,
    lookupAugmentedMutationRecord,
    readAugmentedManifestFile,
  )
import Test.Syd.Mutation.Forest (annotateTestForestWithIds, filterTestForestByTrie, reorderForMutationChild, testIdTrieFromList)
import Test.Syd.Mutation.Runtime (parseMutationId, setActiveMutation)
import Test.Syd.Mutation.TestBaselineMap (TestBaselineMap (..), readTestBaselineMapDirIfExists)
import Test.Syd.Mutation.TestId (TestId)
import Test.Syd.MutationMode.Stagger (newStagger, staggerTestForest)
import Test.Syd.OptParse
import Test.Syd.Output (printOutputSpecForest)
import Test.Syd.Run (Timed (..))
import Test.Syd.Runner.Asynchronous (runSpecForestAsynchronouslyCancellingOnFailFast)
import Test.Syd.SpecDef (ResultForest, SpecDefForest, TestForest, shouldExitFail)

-- | Child process: run only the tests covering a single mutation and exit
-- with the appropriate exit code.
--
-- When @mutationChildSuiteName@ is set, only the covering tests for that
-- suite are run.  Otherwise the union of all suites' covering tests is used
-- (single-suite / backward-compatible behaviour).
runSingleMutationMode :: Settings -> MutationChildSettings -> Spec -> IO ()
runSingleMutationMode settings mutChild spec = do
  -- The parent runs one child per capability, and a child only runs a second
  -- test while the one before it looks hung.
  -- More capabilities would only make every child run the parallel garbage
  -- collector on every core, and slow the others down.
  -- This is a no-op in a program built without -threaded.
  setNumCapabilities 1
  mid <- case parseMutationId (mutationChildId mutChild) of
    Nothing -> fail "runSingleMutationMode: no valid mutation-child id"
    Just m -> pure m
  augmented <- readAugmentedManifestFile (mutationChildAugmentedManifestDir mutChild)
  specForest <- mutationChildSpecForest settings spec
  let coveringTestsMap =
        maybe
          Map.empty
          augmentedMutationRecordCoveringTests
          (lookupAugmentedMutationRecord mid augmented)
      coveringTests :: [TestId]
      coveringTests = case mutationChildSuiteName mutChild of
        Just suiteName ->
          fromMaybe [] (Map.lookup suiteName coveringTestsMap)
        Nothing ->
          -- single-suite / backward-compat: union of all suites
          concatMap snd (Map.toList coveringTestsMap)
      idForest = annotateTestForestWithIds specForest
      forest = case coveringTests of
        [] -> idForest
        ts -> filterTestForestByTrie (testIdTrieFromList ts) idForest
  mBaseline <- readTestBaselineMapDirIfExists (mutationChildAugmentedManifestDir mutChild)
  setActiveMutation (Just mid)
  timedResult <-
    runMutationChildForest
      settings
      (mutationChildConcurrentTests mutChild)
      (fmap (\(TestBaselineMap costs) -> costs) mBaseline)
      forest
  setActiveMutation Nothing
  printOutputSpecForest settings timedResult
  if shouldExitFail settings (timedValue timedResult)
    then exitWith (ExitFailure 1)
    else exitSuccess

-- | Run a child's covering tests, given each one's baseline, until the first
-- one fails.
--
-- The tests run cheapest first, so the run reaches a killing test sooner.
-- This is a drop-in alternative to execution-order randomisation, so
-- 'reorderForMutationChild' only reorders when the suite has randomisation
-- enabled; if the author fixed the order (--no-randomise-execution-order), the
-- forest is left as-is.
--
-- The tests run one at a time, except that a test that has overrun its
-- baseline by far lets the next one start alongside it, up to the given
-- number at once (see "Test.Syd.MutationMode.Stagger").
-- Otherwise a mutation that makes one covering test loop forever would hold up
-- the others until that test times out, even when another would kill the
-- mutation in milliseconds.
runMutationChildForest ::
  Settings ->
  -- | How many covering tests may run at once.
  Word ->
  -- | Each covering test's baseline, in microseconds.
  Maybe (Map TestId Word) ->
  SpecDefForest '[] () TestId ->
  IO (Timed ResultForest)
runMutationChildForest settings concurrentTests mBaselines forest = do
  let orderedForest = reorderForMutationChild (settingRandomiseExecutionOrder settings) mBaselines forest
  stagger <- newStagger
  let staggeredForest = staggerTestForest stagger (fromMaybe Map.empty mBaselines) orderedForest
  runSpecForestAsynchronouslyCancellingOnFailFast
    (mutationChildSettings settings)
    concurrentTests
    staggeredForest

-- | The forest a child runs.
--
-- A test takes its settings, such as how far to shrink, when it is defined, so
-- the forest is defined with the child's settings rather than only run with
-- them.
mutationChildSpecForest :: Settings -> Spec -> IO (TestForest '[] ())
mutationChildSpecForest settings = execTestDefM (mutationChildSettings settings)

-- | A child only reports whether any covering test failed, so it stops at the
-- first failure, does not shrink it, and does not run it again.
-- Shrinking a large generated value can take minutes, once per killed
-- mutation.
-- Running a failure again cannot make it count as a pass, except for a test
-- marked flaky, which sets its own retries.
mutationChildSettings :: Settings -> Settings
mutationChildSettings settings =
  settings
    { settingThreads = Synchronous,
      settingFailFast = True,
      settingMaxShrinks = 0,
      settingRetries = 0
    }
