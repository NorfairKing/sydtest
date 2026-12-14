module Example.SelfLibSpec (spec) where

import Example.SelfLib
import Test.Syd

spec :: Spec
spec =
  describe "inRange" $ do
    it "includes the lower bound" $
      inRange 0 10 0 `shouldBe` True
    it "includes the upper bound" $
      inRange 0 10 10 `shouldBe` True
    it "excludes a value below the lower bound" $
      inRange 0 10 (-1) `shouldBe` False
    it "excludes a value above the upper bound" $
      inRange 0 10 11 `shouldBe` False
