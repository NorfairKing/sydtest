{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Lets a mutation child start its next covering test while the running one
-- looks hung, and otherwise runs its covering tests one at a time.
--
-- A mutation can make one covering test loop forever while another would
-- kill it in milliseconds.
-- One test at a time would wait for the loop to time out before trying the
-- others, and racing every test from the start would pay for concurrency on
-- every mutation, when almost none of them hang.
--
-- This cannot help against a loop that never allocates: such a loop never
-- yields its capability, so no other test gets to run until it ends.
module Test.Syd.MutationMode.Stagger
  ( Stagger,
    newStagger,
    staggerTestForest,
    Ticket (..),
    withStaggerTurn,
    overrunThresholdMicros,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (STM, TVar, atomically, check, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception (bracket_)
import Control.Monad (when)
import Control.Monad.State.Strict (State, evalState, get, put)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Test.Syd.Mutation.TestId (TestId)
import Test.Syd.SpecDef

-- | Which tests have started, and whether the running ones have overrun.
data Stagger = Stagger
  { -- | The next test allowed to start.
    staggerNextTicket :: !(TVar Ticket),
    -- | For each running test, whether it has overrun its threshold.
    staggerRunning :: !(TVar (Map Ticket (TVar Bool)))
  }

-- | A test's place in the order its runner starts tests in.
newtype Ticket = Ticket {unTicket :: Word}
  deriving (Show, Eq, Ord)

newStagger :: IO Stagger
newStagger = do
  staggerNextTicket <- newTVarIO (Ticket 0)
  staggerRunning <- newTVarIO Map.empty
  pure Stagger {..}

-- | Make every test in a forest wait for its turn ('withStaggerTurn').
--
-- Each test's threshold comes from its baseline, looked up by the 'TestId' it
-- is annotated with; a test without one gets the minimum threshold.
staggerTestForest :: Stagger -> Map TestId Word -> SpecDefForest '[] () TestId -> SpecDefForest '[] () ()
staggerTestForest stagger baselines forest = evalState (goForest forest) (Ticket 0)
  where
    goForest :: SpecDefForest outers inner TestId -> State Ticket (SpecDefForest outers inner ())
    goForest = mapM goTree

    -- [tag:StaggerTicketOrder] Tickets are handed out in the order the
    -- asynchronous runner starts tests in: depth-first, in forest order.
    -- If the runner started them in another order, a test could wait for a
    -- turn that comes only after its own, forever.
    goTree :: SpecDefTree outers inner TestId -> State Ticket (SpecDefTree outers inner ())
    goTree = \case
      DefSpecifyNode t td tid -> do
        ticket <- get
        put (Ticket (unTicket ticket + 1))
        let threshold = overrunThresholdMicros (Map.findWithDefault 0 tid baselines)
            run progress supply = withStaggerTurn stagger ticket threshold (testDefVal td progress supply)
        pure $ DefSpecifyNode t td {testDefVal = run} ()
      DefPendingNode t mr -> pure $ DefPendingNode t mr
      DefDescribeNode t sub -> DefDescribeNode t <$> goForest sub
      DefSetupNode func sub -> DefSetupNode func <$> goForest sub
      DefBeforeAllNode func sub -> DefBeforeAllNode func <$> goForest sub
      DefBeforeAllWithNode func sub -> DefBeforeAllWithNode func <$> goForest sub
      DefWrapNode func sub -> DefWrapNode func <$> goForest sub
      DefAroundAllNode func sub -> DefAroundAllNode func <$> goForest sub
      DefAroundAllWithNode func sub -> DefAroundAllWithNode func <$> goForest sub
      DefAfterAllNode func sub -> DefAfterAllNode func <$> goForest sub
      DefParallelismNode p sub -> DefParallelismNode (staggeredParallelism p) <$> goForest sub
      DefRandomisationNode eor sub -> DefRandomisationNode eor <$> goForest sub
      DefTimeoutNode func sub -> DefTimeoutNode func <$> goForest sub
      DefRetriesNode func sub -> DefRetriesNode func <$> goForest sub
      DefFlakinessNode fm sub -> DefFlakinessNode fm <$> goForest sub
      DefExpectationNode em sub -> DefExpectationNode em <$> goForest sub

    -- A group bounded to a few tests at once makes a test take one of the
    -- group's slots before it waits for its turn.
    -- A later test can take the last slot first, and then wait forever for
    -- the turn of a test that is waiting for that slot.
    -- Running such a group one test at a time keeps within its bound, at the
    -- cost of not getting past a test in it that hangs.
    staggeredParallelism :: Parallelism -> Parallelism
    staggeredParallelism = \case
      Parallel -> Parallel
      ParallelWith _ -> Sequential
      Sequential -> Sequential

-- | Run a test once it is its turn and every test still running has overrun
-- its threshold.
--
-- Turns go in ticket order, so tests still start cheapest first.
-- A test that runs again, because it is marked flaky, had its turn already
-- and does not wait for another.
withStaggerTurn ::
  Stagger ->
  Ticket ->
  -- | How long this test may run, in microseconds, before the next one may
  -- start alongside it.
  Int ->
  IO a ->
  IO a
withStaggerTurn Stagger {..} ticket thresholdMicros action = do
  overrun <- newTVarIO False
  bracket_
    (atomically (admit overrun))
    (atomically (modifyTVar' staggerRunning (Map.delete ticket)))
    $ withAsync
      (threadDelay thresholdMicros >> atomically (writeTVar overrun True))
      (const action)
  where
    admit :: TVar Bool -> STM ()
    admit overrun = do
      next <- readTVar staggerNextTicket
      when (ticket >= next) $ do
        check (ticket == next)
        running <- readTVar staggerRunning
        overruns <- mapM readTVar (Map.elems running)
        check (and overruns)
        writeTVar staggerNextTicket (Ticket (unTicket next + 1))
      modifyTVar' staggerRunning (Map.insert ticket overrun)

-- | How long a test may run before the next covering test starts alongside
-- it, in microseconds, given its baseline in microseconds.
--
-- Ten times the baseline matches how far a mutation's budget lets its tests
-- overrun.
-- The floor is there because a test whose baseline is a few milliseconds
-- overruns ten times that from garbage collection and scheduling alone.
overrunThresholdMicros :: Word -> Int
overrunThresholdMicros baselineMicros =
  let minimumMicros = 1000000 :: Integer
   in fromInteger $
        min
          (toInteger (maxBound :: Int))
          (max minimumMicros (10 * toInteger baselineMicros))
