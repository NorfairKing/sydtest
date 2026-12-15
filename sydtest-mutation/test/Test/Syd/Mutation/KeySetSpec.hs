module Test.Syd.Mutation.KeySetSpec (spec) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Async (forConcurrently_)
import qualified Data.IntSet as IntSet
import Test.Syd
import Test.Syd.Mutation.KeySet
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "insertKeySet" $ do
    it "holds exactly the inserted keys" $
      forAllValid $ \keys -> do
        keySet <- newKeySet
        mapM_ (insertKeySet keySet) keys
        keySetToIntSet keySet `shouldReturn` IntSet.fromList keys

    it "holds exactly the inserted keys when it has to grow several times" $
      forAllValid $ \offset -> do
        let keys = map (\i -> offset + i * 7919) [-5000 .. 5000]
        keySet <- newKeySet
        mapM_ (insertKeySet keySet) keys
        mapM_ (insertKeySet keySet) keys
        keySetToIntSet keySet `shouldReturn` IntSet.fromList keys

    it "holds exactly the inserted keys when many threads insert at once" $
      forAllValid $ \offset -> do
        let keysOf :: Int -> [Int]
            keysOf thread = map (\i -> offset + i * 104729) [thread * 1000 .. thread * 1000 + 3000]
        let threads = [0 .. 7]
        keySet <- newKeySet
        forConcurrently_ threads $ \thread -> mapM_ (insertKeySet keySet) (keysOf thread)
        keySetToIntSet keySet `shouldReturn` IntSet.fromList (concatMap keysOf threads)

    -- Coverage is recorded under unsafeDupablePerformIO, so an insert can be
    -- stopped at any point and never resumed.
    it "holds exactly the inserted keys after inserts and growth were stopped partway" $
      forAllValid $ \offset -> do
        let keysOf :: Int -> [Int]
            keysOf thread = map (\i -> offset + i * 104729) [thread * 1000 .. thread * 1000 + 3000]
        let threads = [0 .. 7]
        keySet <- newKeySet
        inserters <- mapM (\thread -> forkIO (mapM_ (insertKeySet keySet) (keysOf thread))) threads
        threadDelay 100
        mapM_ killThread inserters
        mapM_ (insertKeySet keySet) (concatMap keysOf threads)
        keySetToIntSet keySet `shouldReturn` IntSet.fromList (concatMap keysOf threads)
