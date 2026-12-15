{-# LANGUAGE OverloadedStrings #-}

module Test.Syd.Mutation.ForestSpec (spec) where

import qualified Data.List.NonEmpty as NE
import Test.Syd
import Test.Syd.Mutation.Forest
import Test.Syd.Mutation.TestId (TestId (..), renderTestId)
import Test.Syd.OptParse

spec :: Spec
spec =
  describe "rotateTestForest" $ do
    it "starts at the given position and runs the tests before it last" $ do
      forest <-
        execTestDefM (defaultSettings {settingRandomiseExecutionOrder = False}) $ do
          it "a" (pure () :: IO ())
          it "b" (pure () :: IO ())
          it "c" (pure () :: IO ())
      map (renderTestId . fst) (flattenTestForestWithIds (rotateTestForest 1 forest))
        `shouldBe` ["b", "c", "a"]

    it "leaves the order alone at the first position" $ do
      forest <-
        execTestDefM (defaultSettings {settingRandomiseExecutionOrder = False}) $ do
          it "a" (pure () :: IO ())
          it "b" (pure () :: IO ())
      map (renderTestId . fst) (flattenTestForestWithIds (rotateTestForest 0 forest))
        `shouldBe` ["a", "b"]

    it "wraps a position past the last test around" $ do
      forest <-
        execTestDefM (defaultSettings {settingRandomiseExecutionOrder = False}) $ do
          it "a" (pure () :: IO ())
          it "b" (pure () :: IO ())
          it "c" (pure () :: IO ())
      map (renderTestId . fst) (flattenTestForestWithIds (rotateTestForest 4 forest))
        `shouldBe` ["b", "c", "a"]

    it "splits a group at the position and keeps every test in it" $ do
      forest <-
        execTestDefM (defaultSettings {settingRandomiseExecutionOrder = False}) $ do
          describe "group" $ do
            it "a" (pure () :: IO ())
            it "b" (pure () :: IO ())
          it "c" (pure () :: IO ())
      -- The group ends up on both sides, as two groups of the same name, so the
      -- second one gets a sibling index of its own in the rotated forest.
      [map fst (NE.toList steps) | (TestId steps, ()) <- flattenTestForestWithIds (rotateTestForest 1 forest)]
        `shouldBe` [["group", "b"], ["c"], ["group", "a"]]
