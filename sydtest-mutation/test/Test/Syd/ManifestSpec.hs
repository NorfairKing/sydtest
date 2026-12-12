{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.Syd.ManifestSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as SB
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Syd
import Test.Syd.Mutation.Manifest
import Test.Syd.Mutation.Runtime (MutationId (..), MutationKey (..), mutationKey)
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  genValidSpec @MutationRecord
  jsonSpec @MutationRecord

  genValidSpec @MutationGroup
  jsonSpec @MutationGroup

  genValidSpec @MutationManifest
  jsonSpec @MutationManifest

  describe "MutationManifest forward compatibility" $
    it "decodes a manifest written before optional fields were added" $ do
      bytes <- SB.readFile "test_resources/legacy-mutation-manifest.json"
      case Aeson.eitherDecodeStrict bytes of
        Left err -> expectationFailure $ "failed to decode legacy manifest: " ++ err
        Right (MutationManifest groups) -> case groups of
          [MutationGroup [r]] -> do
            -- Fields that were absent should decode to their documented defaults.
            mutRecEndLine r `shouldBe` 0
            mutRecSourceFile r `shouldBe` Nothing
            mutRecSourceLines r `shouldBe` []
            mutRecMutatedLines r `shouldBe` []
            mutRecContextBefore r `shouldBe` []
            mutRecContextAfter r `shouldBe` []
            mutRecCoveringTests r `shouldBe` Nothing
          _ -> expectationFailure $ "unexpected manifest shape: " ++ show groups

  describe "mutationKeyIndex" $ do
    it "indexes every id of a manifest under its own key" $
      forAllValid $ \manifest@(MutationManifest groups) ->
        mutationKeyIndex mutationKey manifest
          `shouldBe` Right
            ( Map.fromList
                [ (mutationKey (mutRecId r), mutRecId r)
                | MutationGroup rs <- groups,
                  r <- rs
                ]
            )

    it "does not count an id that appears twice as a collision" $
      forAllValid $ \r ->
        mutationKeyIndex (const (MutationKey 0)) (MutationManifest [MutationGroup [r, r]])
          `shouldBe` Right (Map.singleton (MutationKey 0) (mutRecId r))

    it "reports two distinct ids that share a key" $
      forAllValid $ \r1 -> do
        let MutationId parts = mutRecId r1
        let r2 = r1 {mutRecId = MutationId (parts ++ ["other"])}
        mutationKeyIndex (const (MutationKey 0)) (MutationManifest [MutationGroup [r1, r2]])
          `shouldBe` Left
            MutationKeyCollision
              { mutationKeyCollisionFirst = mutRecId r1,
                mutationKeyCollisionSecond = mutRecId r2
              }

  describe "mutationIdsInModules" $ do
    it "selects every mutation when given every module" $
      forAllValid $ \manifest@(MutationManifest groups) ->
        mutationIdsInModules
          (Set.fromList [mutRecModule r | MutationGroup rs <- groups, r <- rs])
          manifest
          `shouldBe` Set.fromList [mutRecId r | MutationGroup rs <- groups, r <- rs]

    it "selects a module's mutations regardless of the other modules in the manifest" $
      forAllValid $ \(modules, m1, m2) ->
        mutationIdsInModules modules (m1 <> m2)
          `shouldBe` (mutationIdsInModules modules m1 `Set.union` mutationIdsInModules modules m2)
