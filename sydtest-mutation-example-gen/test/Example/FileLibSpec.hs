module Example.FileLibSpec (spec) where

import Example.FileLib
import Test.Syd

spec :: Spec
spec = do
  describe "greeting" $
    it "is what the file says" $
      greeting `shouldBe` "Hello from a file\n"
  describe "isGreeting" $ do
    it "accepts the greeting" $
      isGreeting greeting `shouldBe` True
    it "rejects anything else" $
      isGreeting "Goodbye" `shouldBe` False
  describe "versionString" $
    it "is the package's version" $
      versionString `shouldBe` "0.0.0.0"
