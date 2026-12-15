{-# LANGUAGE OverloadedStrings #-}

module Test.Syd.MutationMode.SingleSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever, void)
import Data.IORef
import Data.Text (Text)
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Syd
import Test.Syd.Mutation.Forest (annotateTestForestWithIds)
import Test.Syd.MutationMode.Single (mutationChildSettings, mutationChildSpecForest, runMutationChildForest)
import Test.Syd.OptParse

spec :: Spec
spec = do
  describe "runMutationChildForest" $ do
    it "fails without waiting for a covering test that hangs before the failing one" $ do
      let settings = defaultSettings {settingRandomiseExecutionOrder = False}
          covering :: Spec
          covering = do
            it "hangs" (forever (threadDelay 1000000) :: IO ())
            it "fails" (expectationFailure "killed" :: IO ())
      forest <- annotateTestForestWithIds <$> mutationChildSpecForest settings covering
      -- Well within sydtest's own per-test timeout, which is what would end
      -- the hang otherwise.
      mResult <- timeout (30 * 1000000) (runMutationChildForest settings 4 Nothing forest)
      fmap (shouldExitFail settings . timedValue) mResult `shouldBe` Just True

    it "passes only once a slow covering test has passed too" $ do
      let settings = defaultSettings {settingRandomiseExecutionOrder = False}
      events <- newIORef ([] :: [Text])
      let record e = atomicModifyIORef' events (\es -> (e : es, ()))
          covering :: Spec
          covering = do
            it "slow" $ do
              threadDelay 2000000
              record "slow passed"
            it "quick" (record "quick passed")
      forest <- annotateTestForestWithIds <$> mutationChildSpecForest settings covering
      result <- runMutationChildForest settings 4 Nothing forest
      shouldExitFail settings (timedValue result) `shouldBe` False
      (reverse <$> readIORef events) `shouldReturn` ["quick passed", "slow passed"]

    it "fails when a slow covering test fails after the ones after it passed" $ do
      let settings = defaultSettings {settingRandomiseExecutionOrder = False}
          covering :: Spec
          covering = do
            it "slow" $ do
              threadDelay 2000000
              expectationFailure "killed" :: IO ()
            it "quick" (pure () :: IO ())
      forest <- annotateTestForestWithIds <$> mutationChildSpecForest settings covering
      result <- runMutationChildForest settings 4 Nothing forest
      shouldExitFail settings (timedValue result) `shouldBe` True

    -- A test that holds the group's slot while waiting for its turn would
    -- keep the test whose turn it is from ever getting that slot.
    it "finishes a group of covering tests that may run only one at a time" $ do
      let settings = defaultSettings {settingRandomiseExecutionOrder = False}
          covering :: Spec
          covering = parallelWith 1 $ mapM_ (\i -> it (show i) (pure () :: IO ())) [1 .. 100 :: Int]
      forest <- annotateTestForestWithIds <$> mutationChildSpecForest settings covering
      mResult <- timeout (30 * 1000000) (runMutationChildForest settings 4 Nothing forest)
      fmap (shouldExitFail settings . timedValue) mResult `shouldBe` Just False

    it "runs one test at a time when it may run only one at once" $ do
      let settings = defaultSettings {settingRandomiseExecutionOrder = False}
      events <- newIORef ([] :: [Text])
      let record e = atomicModifyIORef' events (\es -> (e : es, ()))
          covering :: Spec
          covering = do
            it "slow" $ do
              threadDelay 1500000
              record "slow passed"
            it "quick" (record "quick passed")
      forest <- annotateTestForestWithIds <$> mutationChildSpecForest settings covering
      result <- runMutationChildForest settings 1 Nothing forest
      shouldExitFail settings (timedValue result) `shouldBe` False
      (reverse <$> readIORef events) `shouldReturn` ["slow passed", "quick passed"]

  describe "mutationChildSpecForest" $
    -- A test that shrank its failing input would be run again for every
    -- shrink step, and once more for every retry.
    it "runs a failing property once, without shrinking or retrying it" $ do
      runs <- newIORef (0 :: Int)
      let failing :: Spec
          failing =
            it "fails" $
              forAllShrink (pure (100 :: Word)) shrink $ \_ ->
                ioProperty $ do
                  modifyIORef' runs succ
                  pure False
      forest <- mutationChildSpecForest defaultSettings failing
      void $ runSpecForestSynchronously (mutationChildSettings defaultSettings) forest
      readIORef runs `shouldReturn` 1

  describe "mutationChildSettings" $
    it "runs one test at a time, stops at the first failure, and neither shrinks nor retries it" $
      mutationChildSettings defaultSettings
        `shouldBe` defaultSettings
          { settingThreads = Synchronous,
            settingFailFast = True,
            settingMaxShrinks = 0,
            settingRetries = 0
          }
