{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.Syd.Mutation.Driver.OptParseSpec (spec) where

import Test.Syd
import Test.Syd.Mutation.Driver.Gen ()
import Test.Syd.Mutation.Driver.OptParse
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "SuiteConfig" $
    genValidSpec @SuiteConfig

  describe "SuitePkgSpec" $
    genValidSpec @SuitePkgSpec

  describe "ChildCapabilities" $
    genValidSpec @ChildCapabilities

  describe "parseChildCapabilities" $ do
    it "parses 'linked'" $
      parseChildCapabilities "linked" `shouldBe` Right ChildCapabilitiesAsLinked
    it "parses a number" $
      parseChildCapabilities "2" `shouldBe` Right (ChildCapabilities 2)
    it "rejects a single capability, whose warning sydtest prints among the test ids" $
      parseChildCapabilities "1"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "parses every valid value as it is written on the command line" $
      forAllValid $ \childCapabilities ->
        let written = case childCapabilities of
              ChildCapabilitiesAsLinked -> "linked"
              ChildCapabilities n -> show n
         in parseChildCapabilities written `shouldBe` Right childCapabilities
    it "rejects zero" $
      parseChildCapabilities "0"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects a negative number" $
      parseChildCapabilities "-1"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects a count that does not fit in a Word instead of wrapping it" $
      parseChildCapabilities "18446744073709551617"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects the empty string" $
      parseChildCapabilities ""
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects anything else" $
      parseChildCapabilities "all"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)

  describe "MutationDriverSettings" $
    genValidSpec @MutationDriverSettings

  describe "CoverageSettings" $
    genValidSpec @CoverageSettings

  describe "DiffSource" $
    genValidSpec @DiffSource

  describe "DiffSettings" $
    genValidSpec @DiffSettings

  describe "parseSuitePkgSpec" $ do
    it "parses PNAME=ROOT=RESOURCE_DIR" $
      parseSuitePkgSpec "mypkg=/nix/store/abc/=/nix/store/def/"
        `shouldSatisfy` (\case Right _ -> True; Left _ -> False)
    it "rejects an empty PNAME" $
      parseSuitePkgSpec "=/nix/store/abc/=/nix/store/def/"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects when fewer than three components" $
      parseSuitePkgSpec "mypkg=/nix/store/abc/"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects when more than three components" $
      parseSuitePkgSpec "a=/b/=/c/=extra"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects a relative path for the built-test-pkg root" $
      parseSuitePkgSpec "mypkg=relative/path=/nix/store/def/"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
    it "rejects a relative path for the resource dir" $
      parseSuitePkgSpec "mypkg=/nix/store/abc/=relative/path"
        `shouldSatisfy` (\case Left _ -> True; Right _ -> False)
