{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.ChildRtsSpec (spec) where

import Path (fromAbsFile, relfile, (</>))
import Path.IO (doesFileExist, withSystemTempDir)
import Test.Syd
import Test.Syd.Mutation.Driver.ChildRts
import Test.Syd.Mutation.Driver.Executable (writeExecutableFile)
import Test.Syd.Mutation.Driver.OptParse (ChildCapabilities (..))

spec :: Spec
spec = do
  describe "childCapabilitiesRtsFlags" $ do
    it "passes no flags to keep the suite's own RTS options" $
      childCapabilitiesRtsFlags ChildCapabilitiesAsLinked `shouldBe` []
    it "sets the capability count" $
      childCapabilitiesRtsFlags (ChildCapabilities 2) `shouldBe` ["-N2"]

  describe "withChildRtsFlags" $ do
    it "leaves the arguments alone without RTS flags" $
      withChildRtsFlags [] ["--mutation-coverage-list"]
        `shouldBe` ["--mutation-coverage-list"]
    it "appends the RTS flags in their own block" $
      withChildRtsFlags ["-N2", "-M4g"] ["--mutation-coverage-list"]
        `shouldBe` ["--mutation-coverage-list", "+RTS", "-N2", "-M4g", "-RTS"]

  describe "acceptedChildRtsFlags" $ do
    it "keeps the flags for a suite that starts with them" $
      withSystemTempDir "child-rts-accepts" $ \dir -> do
        let exe = dir </> [relfile|suite-exe|]
        writeExecutableFile exe (unlines ["#!/bin/sh", "exit 0"])
        flags <- acceptedChildRtsFlags "suite" Nothing exe ["-N2"]
        flags `shouldBe` ["-N2"]

    it "drops the flags for a suite that refuses RTS options, as one linked with -rtsopts=none does" $
      withSystemTempDir "child-rts-refuses" $ \dir -> do
        let exe = dir </> [relfile|suite-exe|]
        writeExecutableFile
          exe
          ( unlines
              [ "#!/bin/sh",
                "for a in \"$@\"; do",
                "  if [ \"$a\" = +RTS ]; then",
                "    echo 'suite-exe: RTS options are disabled. Link with -rtsopts to enable them.' >&2",
                "    exit 1",
                "  fi",
                "done",
                "exit 0"
              ]
          )
        flags <- acceptedChildRtsFlags "suite" Nothing exe ["-N2"]
        flags `shouldBe` []

    it "keeps the flags a suite accepts and drops the ones it refuses, as one linked with -rtsopts=some does" $
      withSystemTempDir "child-rts-some" $ \dir -> do
        let exe = dir </> [relfile|suite-exe|]
        writeExecutableFile
          exe
          ( unlines
              [ "#!/bin/sh",
                "for a in \"$@\"; do",
                "  case \"$a\" in",
                "    -M*) echo 'suite-exe: Most RTS options are disabled. Link with -rtsopts to enable them.' >&2; exit 1 ;;",
                "  esac",
                "done",
                "exit 0"
              ]
          )
        flags <- acceptedChildRtsFlags "suite" Nothing exe ["-N2", "-M4g"]
        flags `shouldBe` ["-N2"]

    it "does not start the suite when there are no flags to ask about" $
      withSystemTempDir "child-rts-linked" $ \dir -> do
        let exe = dir </> [relfile|suite-exe|]
            marker = dir </> [relfile|started|]
        writeExecutableFile exe (unlines ["#!/bin/sh", "touch '" ++ fromAbsFile marker ++ "'", "exit 0"])
        flags <- acceptedChildRtsFlags "suite" Nothing exe []
        started <- doesFileExist marker
        (flags, started) `shouldBe` ([], False)
