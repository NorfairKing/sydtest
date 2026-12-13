{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.PerSpecSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Path
import Path.IO (ensureDir, listDirRecurRel, withSystemTempDir)
import System.Exit (ExitCode (..))
import Test.Syd
import Test.Syd.Mutation.Driver.ModuleGraph
import Test.Syd.Mutation.Driver.OptParse
import Test.Syd.Mutation.Driver.PerSpec

spec :: Spec
spec = do
  describe "specClosureLayout" $ do
    it "holds the spec's closure and the suite's main, leaving alone every module that is not the library's" $
      specClosureLayout exampleGraph testMain (ModuleName "BSpec")
        `shouldBe` Just
          ClosureLayout
            { closureLayoutFiles =
                Set.fromList
                  [ testMain,
                    SourceFile LibrarySide [relfile|A.hs|],
                    SourceFile LibrarySide [relfile|B.hs|],
                    SourceFile TestSide [relfile|BSpec.hs|],
                    SourceFile TestSide [relfile|Helper.hs|]
                  ],
              closureLayoutPluginExceptions = Set.fromList (map ModuleName ["BSpec", "Helper", "Main"]),
              closureLayoutTargets = [testMain]
            }
    it "is nothing for a spec that reaches none of the library's modules" $
      specClosureLayout exampleGraph testMain (ModuleName "NothingSpec") `shouldBe` Nothing

  describe "unreachedClosureLayout" $ do
    it "holds the library modules that no spec imports, with their closures" $
      unreachedClosureLayout exampleGraph (Set.fromList (map ModuleName ["ASpec", "NothingSpec"]))
        `shouldBe` Just
          ClosureLayout
            { closureLayoutFiles =
                Set.fromList
                  [ SourceFile LibrarySide [relfile|A.hs|],
                    SourceFile LibrarySide [relfile|B.hs|],
                    SourceFile LibrarySide [relfile|C.hs|]
                  ],
              closureLayoutPluginExceptions = Set.empty,
              closureLayoutTargets =
                [ SourceFile LibrarySide [relfile|B.hs|],
                  SourceFile LibrarySide [relfile|C.hs|]
                ]
            }
    it "is nothing when every library module is imported by a spec" $
      unreachedClosureLayout exampleGraph (Set.fromList (map ModuleName ["BSpec", "CSpec"])) `shouldBe` Nothing

  describe "renderGhcArgs" $
    it "renders the plugin's exceptions and the targets, one per line" $
      renderGhcArgs
        ClosureLayout
          { closureLayoutFiles = Set.empty,
            closureLayoutPluginExceptions = Set.fromList (map ModuleName ["Main", "Helper"]),
            closureLayoutTargets = [testMain]
          }
        `shouldBe` "-fplugin-opt=Test.Syd.Mutation.Plugin:--exceptions=Helper,Main\ntest/Spec.hs\n"

  describe "escapeResponseFileArg" $ do
    it "leaves a plain argument alone" $
      escapeResponseFileArg "lib/Example/Lib.hs" `shouldBe` "lib/Example/Lib.hs"
    it "escapes whitespace, quotes and backslashes" $
      escapeResponseFileArg "a b\"c'd\\e" `shouldBe` "a\\ b\\\"c\\'d\\\\e"

  describe "runPerSpecClosures" $ do
    it "writes each spec's closure, the unreached modules' closure, and nothing for a spec that reaches no library module" $
      withSystemTempDir "per-spec-closures-test" $ \dir -> do
        let libDir = dir </> [reldir|lib|]
            testDir = dir </> [reldir|test|]
            out = dir </> [reldir|out|]
            write d f contents = do
              ensureDir (parent (d </> f))
              SB.writeFile (fromAbsFile (d </> f)) contents
        write libDir [relfile|A.hs|] "module A where\n"
        write libDir [relfile|B.hs|] "module B where\nimport A\n"
        write libDir [relfile|C.hs|] "module C where\n"
        write testDir [relfile|Spec.hs|] "{-# OPTIONS_GHC -F -pgmF sydtest-discover #-}\n"
        write testDir [relfile|ASpec.hs|] "module ASpec where\nimport A\n"
        write testDir [relfile|BSpec.hs|] "module BSpec where\nimport B\nimport Helper\n"
        write testDir [relfile|Helper.hs|] "module Helper where\n"
        write testDir [relfile|NothingSpec.hs|] "module NothingSpec where\n"
        write dir [relfile|A-edited.hs|] "-- An edit.\nmodule A where\n"
        let specOut name = out </> name
        runPerSpecClosures
          PerSpecClosuresSettings
            { perSpecClosuresSettingLibraryDirs = [libDir],
              perSpecClosuresSettingTestDirs = [testDir],
              perSpecClosuresSettingTestMain = [relfile|Spec.hs|],
              perSpecClosuresSettingSpecs =
                [ SpecOutput (ModuleName "ASpec") (specOut [reldir|ASpec|]),
                  SpecOutput (ModuleName "BSpec") (specOut [reldir|BSpec|]),
                  SpecOutput (ModuleName "NothingSpec") (specOut [reldir|NothingSpec|])
                ],
              perSpecClosuresSettingUnreachedOutDir = out </> [reldir|unreached|],
              perSpecClosuresSettingGraphOutDir = out </> [reldir|graph|],
              perSpecClosuresSettingModuleOverrides = [ModuleOverride (ModuleName "A") (dir </> [relfile|A-edited.hs|])],
              perSpecClosuresSettingCompiledFromSource = []
            }
        (_, files) <- listDirRecurRel out
        contents <- mapM (\f -> (,) (fromRelFile f) <$> SB.readFile (fromAbsFile (out </> f))) files
        Map.fromList contents
          `shouldBe` Map.fromList
            [ ("ASpec/ghc-args", "-fplugin-opt=Test.Syd.Mutation.Plugin:--exceptions=ASpec,Main\ntest/Spec.hs\n"),
              ("ASpec/src/lib/A.hs", "-- An edit.\nmodule A where\n"),
              ("ASpec/src/test/ASpec.hs", "module ASpec where\nimport A\n"),
              ("ASpec/src/test/Spec.hs", "{-# OPTIONS_GHC -F -pgmF sydtest-discover #-}\n"),
              ("BSpec/ghc-args", "-fplugin-opt=Test.Syd.Mutation.Plugin:--exceptions=BSpec,Helper,Main\ntest/Spec.hs\n"),
              ("BSpec/src/lib/A.hs", "-- An edit.\nmodule A where\n"),
              ("BSpec/src/lib/B.hs", "module B where\nimport A\n"),
              ("BSpec/src/test/BSpec.hs", "module BSpec where\nimport B\nimport Helper\n"),
              ("BSpec/src/test/Helper.hs", "module Helper where\n"),
              ("BSpec/src/test/Spec.hs", "{-# OPTIONS_GHC -F -pgmF sydtest-discover #-}\n"),
              ("unreached/ghc-args", "lib/C.hs\n"),
              ("unreached/src/lib/C.hs", "module C where\n"),
              ("graph/closures.json", "{\"ASpec\":[\"A\",\"ASpec\"],\"BSpec\":[\"A\",\"B\",\"BSpec\",\"Helper\"],\"NothingSpec\":[\"NothingSpec\"]}"),
              ("graph/unreached.json", "[\"C\"]")
            ]

    it "refuses a package that is also in the compiler's package set" $
      withSystemTempDir "per-spec-closures-test" $ \dir ->
        runPerSpecClosures
          PerSpecClosuresSettings
            { perSpecClosuresSettingLibraryDirs = [],
              perSpecClosuresSettingTestDirs = [],
              perSpecClosuresSettingTestMain = [relfile|Spec.hs|],
              perSpecClosuresSettingSpecs = [],
              perSpecClosuresSettingUnreachedOutDir = dir </> [reldir|unreached|],
              perSpecClosuresSettingGraphOutDir = dir </> [reldir|graph|],
              perSpecClosuresSettingModuleOverrides = [],
              perSpecClosuresSettingCompiledFromSource = ["base"]
            }
          `shouldThrow` (== ExitFailure 1)

testMain :: SourceFile
testMain = SourceFile TestSide [relfile|Spec.hs|]

-- | Library modules A, B (imports A) and C; specs ASpec (imports A), BSpec
-- (imports B and the test module Helper), CSpec (imports C) and NothingSpec
-- (imports nothing).
exampleGraph :: ModuleGraph
exampleGraph =
  let node side file imports =
        ModuleNode
          { moduleNodeFiles = Set.singleton (SourceFile side file),
            moduleNodeImports = Set.fromList (map ModuleName imports)
          }
   in ModuleGraph
        ( Map.fromList
            [ (ModuleName "A", node LibrarySide [relfile|A.hs|] []),
              (ModuleName "B", node LibrarySide [relfile|B.hs|] ["A"]),
              (ModuleName "C", node LibrarySide [relfile|C.hs|] []),
              (ModuleName "Helper", node TestSide [relfile|Helper.hs|] []),
              (ModuleName "ASpec", node TestSide [relfile|ASpec.hs|] ["A"]),
              (ModuleName "BSpec", node TestSide [relfile|BSpec.hs|] ["B", "Helper"]),
              (ModuleName "CSpec", node TestSide [relfile|CSpec.hs|] ["C"]),
              (ModuleName "NothingSpec", node TestSide [relfile|NothingSpec.hs|] [])
            ]
        )
