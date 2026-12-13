{-# LANGUAGE OverloadedStrings #-}

module Test.Syd.Mutation.Driver.Dynamic.DerivationSpec (spec) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as SB
import Data.GenValidity.ByteString ()
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Test.Syd
import Test.Syd.Mutation.Driver.Dynamic.Derivation
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "parseStorePath" $ do
    it "takes the store path of a derivation" $
      parseStorePath "/nix/store/amvs4yyia1bkgbzhck85p6dmn5a1irmr-a-t1.drv"
        `shouldBe` Just (StorePath "amvs4yyia1bkgbzhck85p6dmn5a1irmr-a-t1.drv")
    it "takes the store path that a file is in" $
      parseStorePath "/nix/store/0lr8bh6ilqlhdc6i1qfwmkbq9gnhx7cs-bash-5.3/bin/bash"
        `shouldBe` Just (StorePath "0lr8bh6ilqlhdc6i1qfwmkbq9gnhx7cs-bash-5.3")
    it "refuses a path outside the store" $
      parseStorePath "/usr/bin/bash" `shouldBe` Nothing
    it "refuses a placeholder" $
      parseStorePath "/1rz4g4znpzjwh1xymhjpm42vipw92pr73vdgl6xs1hycac8kf2n9" `shouldBe` Nothing
    it "refuses a store path without a name" $
      parseStorePath "/nix/store/0lr8bh6ilqlhdc6i1qfwmkbq9gnhx7cs" `shouldBe` Nothing

  describe "storePathsIn" $
    it "finds the store paths of a search path" $
      storePathsIn "/nix/store/0lr8bh6ilqlhdc6i1qfwmkbq9gnhx7cs-bash-5.3/bin:/usr/bin:/nix/store/amvs4yyia1bkgbzhck85p6dmn5a1irmr-coreutils/bin"
        `shouldBe` Set.fromList
          [ StorePath "0lr8bh6ilqlhdc6i1qfwmkbq9gnhx7cs-bash-5.3",
            StorePath "amvs4yyia1bkgbzhck85p6dmn5a1irmr-coreutils"
          ]

  describe "sanitiseDerivationName" $ do
    it "replaces the characters of a mutation id that a name may not hold" $
      sanitiseDerivationName "Example.Lib/IntLit/17/26/27/1"
        `shouldBe` "Example.Lib_IntLit_17_26_27_1"
    it "keeps names short enough for a store path" $
      forAllValid $ \t ->
        T.length (sanitiseDerivationName t) `shouldSatisfy` (<= 200)

  describe "nixBase32" $ do
    it "encodes a hash the way nix-hash --to-base32 does" $
      nixBase32 (SHA256.hash SB.empty)
        `shouldBe` "0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73"
    it "uses five bits per character" $
      forAllValid $ \bs ->
        T.length (nixBase32 bs)
          `shouldBe` (if SB.null bs then 0 else (SB.length bs * 8 - 1) `div` 5 + 1)

  describe "outputPlaceholder" $
    it "is what builtins.placeholder gives" $
      outputPlaceholder "out"
        `shouldBe` "/1rz4g4znpzjwh1xymhjpm42vipw92pr73vdgl6xs1hycac8kf2n9"

  describe "caOutputPlaceholder" $
    it "is what builtins.outputOf gives for a derivation's out" $
      caOutputPlaceholder (StorePath "amvs4yyia1bkgbzhck85p6dmn5a1irmr-a-t1.drv") "out"
        `shouldBe` "/0n4s0lsxsf44ymcy45wxf2divh6l071r67f15b8kaa6sa8qjbczi"

  describe "derivationJSON" $
    it "renders a derivation the way nix derivation add reads it" $
      pureGoldenLazyByteStringFile "test_resources/dynamic/derivation.json" $
        Aeson.encode $
          derivationJSON
            Derivation
              { derivationName = "example-mutation-Example.Lib_IntLit_17_26_27_1",
                derivationSystem = "x86_64-linux",
                derivationBuilder = "/nix/store/0lr8bh6ilqlhdc6i1qfwmkbq9gnhx7cs-bash-5.3/bin/bash",
                derivationArgs = ["-c", "exec \"$0\" \"$@\"", "/nix/store/x2z0r1p7gajn2fqbqpvjcnrc1dpxi1gn-driver/bin/driver"],
                derivationEnv = Map.fromList [("task", "{}"), ("passAsFile", "task")],
                derivationInputDrvs = Set.singleton (StorePath "amvs4yyia1bkgbzhck85p6dmn5a1irmr-a-t1.drv"),
                derivationInputSrcs =
                  Set.fromList
                    [ StorePath "0lr8bh6ilqlhdc6i1qfwmkbq9gnhx7cs-bash-5.3",
                      StorePath "x2z0r1p7gajn2fqbqpvjcnrc1dpxi1gn-driver"
                    ],
                derivationOutputMethod = OutputNar
              }
