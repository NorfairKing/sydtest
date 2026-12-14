module Example.SelfLibSpec (spec) where

import Example.SelfClient
import Example.SelfLib
import Test.Syd

spec :: Spec
spec =
  describe "inRange" $
    it "includes a value strictly between the bounds" $
      uncurry inRange exampleBounds 5 `shouldBe` True
