{-# LANGUAGE OverloadedStrings #-}

module Test.Syd.Mutation.ForestSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Syd
import Test.Syd.Mutation.Forest
import Test.Syd.Mutation.TestId (TestId (..))
import Test.Syd.OptParse

spec :: Spec
spec =
  describe "annotateTestForestWithIds" $ do
    it "annotates every test with the id it is recorded under" $ do
      forest <-
        execTestDefM (defaultSettings {settingRandomiseExecutionOrder = False}) $ do
          it "a" (pure () :: IO ())
          it "a" (pure () :: IO ())
          describe "d" $ do
            it "a" (pure () :: IO ())
            sequential $ it "b" (pure () :: IO ())
          pending "p"
          it "a" (pure () :: IO ())
      flattenTestForestWithIds (annotateTestForestWithIds forest)
        `shouldBe` [(tid, tid) | (tid, ()) <- flattenTestForestWithIds forest]

    it "keeps a test's id after a same-named sibling before it is filtered out" $ do
      forest <-
        execTestDefM (defaultSettings {settingRandomiseExecutionOrder = False}) $ do
          it "a" (pure () :: IO ())
          it "a" (pure () :: IO ())
      let second = TestId (("a", 1) :| [])
      map snd (flattenTestForestWithIds (filterTestForestByTrie (testIdTrieFromList [second]) (annotateTestForestWithIds forest)))
        `shouldBe` [second]
