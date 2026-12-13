{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.PerSpecBuildSpec (spec) where

import Path
import Test.Syd
import Test.Syd.Mutation.Driver.ModuleGraph (SourceSide (..))
import Test.Syd.Mutation.Driver.PerSpecBuild
import Test.Syd.Mutation.Driver.PerSpecPlan

spec :: Spec
spec = do
  describe "unitArgs" $ do
    it "instruments the library's unit with the plugin and its configuration" $
      unitArgs
        [absdir|/build/|]
        [absdir|/package-db/|]
        (Just [absfile|/config/mutation.yaml|])
        UnitPlan
          { unitPlanId = "per-spec-library",
            unitPlanSide = LibrarySide,
            unitPlanInstrumentation = Instrumented,
            unitPlanDependsOn = [],
            unitPlanFlags = ["-XHaskell2010", "-isrc/"],
            unitPlanTargets = ["A", "B"]
          }
        `shouldBe` [ "-this-unit-id",
                     "per-spec-library",
                     "-outputdir",
                     "/build/per-spec-library/",
                     "-package-db",
                     "/package-db/",
                     "-XHaskell2010",
                     "-isrc/",
                     "-fplugin=Test.Syd.Mutation.Plugin",
                     "-plugin-package=sydtest-mutation-plugin",
                     "-package=sydtest-mutation-plugin",
                     "-fplugin-opt=Test.Syd.Mutation.Plugin:--config-file=/config/mutation.yaml",
                     "-O0",
                     "A",
                     "B"
                   ]
    it "leaves a test unit alone, and points it at the units it depends on" $
      unitArgs
        [absdir|/build/|]
        [absdir|/package-db/|]
        Nothing
        UnitPlan
          { unitPlanId = "per-spec-test-suite",
            unitPlanSide = TestSide,
            unitPlanInstrumentation = NotInstrumented,
            unitPlanDependsOn = ["per-spec-library"],
            unitPlanFlags = ["-itest/"],
            unitPlanTargets = ["test/Spec.hs"]
          }
        `shouldBe` [ "-this-unit-id",
                     "per-spec-test-suite",
                     "-outputdir",
                     "/build/per-spec-test-suite/",
                     "-package-db",
                     "/package-db/",
                     "-package-id",
                     "per-spec-library",
                     "-itest/",
                     "-O0",
                     "test/Spec.hs"
                   ]

  describe "packageDatabaseEntry" $
    it "exposes the unit's modules from its build directory" $
      packageDatabaseEntry
        [absdir|/build/|]
        UnitPlan
          { unitPlanId = "per-spec-library",
            unitPlanSide = LibrarySide,
            unitPlanInstrumentation = Instrumented,
            unitPlanDependsOn = [],
            unitPlanFlags = [],
            unitPlanTargets = ["A", "B"]
          }
        `shouldBe` "name: per-spec-library\nversion: 0\nid: per-spec-library\nkey: per-spec-library\nexposed: True\nexposed-modules: A B\nimport-dirs: /build/per-spec-library/\n"

  describe "linkArgs" $
    it "links the mutation runtime, which the instrumented modules call" $
      linkArgs
        ExecutablePlan
          { executablePlanName = "suite",
            executablePlanLinkFlags = ["-package", "base", "-threaded"]
          }
        `shouldBe` ["-package", "base", "-threaded", "-package", "sydtest-mutation-runtime"]

  describe "renderResponseFile" $
    it "renders one argument per line" $
      renderResponseFile ["-isrc/", "A"] `shouldBe` "-isrc/\nA\n"

  describe "escapeResponseFileArg" $ do
    it "leaves a plain argument alone" $
      escapeResponseFileArg "lib/Example/Lib.hs" `shouldBe` "lib/Example/Lib.hs"
    it "escapes whitespace, quotes and backslashes" $
      escapeResponseFileArg "a b\"c'd\\e" `shouldBe` "a\\ b\\\"c\\'d\\\\e"
