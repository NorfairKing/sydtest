{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Syd.MutationIdSpec (spec) where

import Control.Concurrent.Async (forConcurrently_)
import Control.Exception (bracket_, evaluate)
import qualified Data.Set as Set
import Test.Syd
import Test.Syd.Mutation.Runtime
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @MutationId

  describe "renderMutationId / parseMutationId roundtrip" $
    it "roundtrips valid MutationIds" $
      forAllValid $ \mid_ ->
        parseMutationId (renderMutationId mid_) `shouldBe` Just mid_

  genValidSpec @MutationKey

  describe "mutationKey" $
    -- The plugin and the runtime compute keys in different builds, so a key
    -- must never change for a given id.
    it "gives the same keys as it always has" $
      pureGoldenStringFile "test_resources/mutation-keys.txt" $
        unlines
          [ renderMutationId mid_ ++ " " ++ show (mutationKey mid_)
          | mid_ <-
              [ MutationId ["Example.Lib", "IntLit", "8", "16", "17", "1"],
                MutationId ["Example.Lib", "IntLit", "8", "16", "17", "2"],
                MutationId ["NixCI.Leader.WorkerPrompt", "ConstEmptyList", "125", "13", "21", "1"],
                MutationId ["Ünïcödé", "Op"]
              ]
          ]

  -- The active mutation and the coverage slot are process-global, so these
  -- must not run at the same time as each other.
  sequential $ do
    describe "ifMutation" $
      it "evaluates to the mutated expression only at the active mutation's site" $
        forAllValid $ \active -> do
          let MutationId parts = active
          let other = MutationId (parts ++ ["other"])
          bracket_ (setActiveMutation (Just active)) (setActiveMutation Nothing) $ do
            atActive <- evaluate (ifMutation (mutationKey active) "mutated" "original")
            atOther <- evaluate (ifMutation (mutationKey other) "mutated" "original")
            (atActive, atOther) `shouldBe` ("mutated", "original")

    describe "collectCoverage" $ do
      it "returns the keys of exactly the sites that were evaluated" $
        forAllValid $ \keys -> do
          (_, covered) <- collectCoverage $ mapM_ (\k -> evaluate (ifMutation k () ())) keys
          covered `shouldBe` Set.fromList keys

      it "returns the keys of exactly the sites that were evaluated when many threads evaluate the same sites at once" $
        forAllValid $ \keys -> do
          let sites = map (\k -> ifMutation k () ()) keys
          (_, covered) <- collectCoverage $ forConcurrently_ [1 .. 8 :: Int] $ \_ -> mapM_ evaluate sites
          covered `shouldBe` Set.fromList keys

      it "records only the sites evaluated while no mutation is active" $
        forAllValid $ \(active, during :: [MutationKey], afterwards) -> do
          (_, covered) <- collectCoverage $ do
            bracket_ (setActiveMutation (Just active)) (setActiveMutation Nothing) $
              mapM_ (\k -> evaluate (ifMutation k () ())) during
            mapM_ (\k -> evaluate (ifMutation k () ())) afterwards
          covered `shouldBe` Set.fromList afterwards
