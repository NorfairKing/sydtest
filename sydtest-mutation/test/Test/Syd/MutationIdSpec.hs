{-# LANGUAGE TypeApplications #-}

module Test.Syd.MutationIdSpec (spec) where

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
