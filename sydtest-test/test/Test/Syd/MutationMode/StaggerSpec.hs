{-# LANGUAGE OverloadedStrings #-}

module Test.Syd.MutationMode.StaggerSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_, mapConcurrently_)
import Control.Concurrent.MVar
import Data.IORef
import Data.Text (Text)
import System.Timeout (timeout)
import Test.Syd
import Test.Syd.MutationMode.Stagger

spec :: Spec
spec = do
  describe "withStaggerTurn" $ do
    it "does not start a test while the one before it is within its threshold" $ do
      stagger <- newStagger
      events <- newIORef ([] :: [Text])
      let record e = atomicModifyIORef' events (\es -> (e : es, ()))
      concurrently_
        (withStaggerTurn stagger (Ticket 1) (60 * 1000000) (record "second started"))
        ( withStaggerTurn stagger (Ticket 0) (60 * 1000000) $ do
            record "first started"
            threadDelay 50000
            record "first ended"
        )
      (reverse <$> readIORef events)
        `shouldReturn` ["first started", "first ended", "second started"]

    it "starts the next test once the one before it has overrun" $ do
      stagger <- newStagger
      secondRan <- newEmptyMVar
      -- The first test can only end after the second has run.
      timeout
        (10 * 1000000)
        ( concurrently_
            (withStaggerTurn stagger (Ticket 0) 10000 (takeMVar secondRan))
            (withStaggerTurn stagger (Ticket 1) (60 * 1000000) (putMVar secondRan ()))
        )
        `shouldReturn` Just ()

    it "keeps waiting while any running test is within its threshold" $ do
      stagger <- newStagger
      events <- newIORef ([] :: [Text])
      let record e = atomicModifyIORef' events (\es -> (e : es, ()))
      thirdRan <- newEmptyMVar
      mapConcurrently_
        id
        [ withStaggerTurn stagger (Ticket 0) 10000 (takeMVar thirdRan),
          withStaggerTurn stagger (Ticket 1) (60 * 1000000) $ do
            record "second started"
            threadDelay 50000
            record "second ended",
          withStaggerTurn stagger (Ticket 2) (60 * 1000000) $ do
            record "third started"
            putMVar thirdRan ()
        ]
      (reverse <$> readIORef events)
        `shouldReturn` ["second started", "second ended", "third started"]

    it "starts tests in ticket order" $ do
      stagger <- newStagger
      events <- newIORef ([] :: [Word])
      mapConcurrently_
        ( \t ->
            withStaggerTurn stagger (Ticket t) (60 * 1000000) $
              atomicModifyIORef' events (\es -> (t : es, ()))
        )
        [2, 1, 0]
      (reverse <$> readIORef events) `shouldReturn` [0, 1, 2]

    it "lets a test that runs again through without waiting for another turn" $ do
      stagger <- newStagger
      withStaggerTurn stagger (Ticket 0) (60 * 1000000) (pure ())
      timeout (10 * 1000000) (withStaggerTurn stagger (Ticket 0) (60 * 1000000) (pure ()))
        `shouldReturn` Just ()

  describe "overrunThresholdMicros" $ do
    it "gives a test without a measurable baseline a second" $
      overrunThresholdMicros 0 `shouldBe` 1000000
    it "gives a test ten times its baseline when that is longer than a second" $
      overrunThresholdMicros 500000 `shouldBe` 5000000
    it "does not overflow" $
      overrunThresholdMicros maxBound `shouldBe` maxBound
