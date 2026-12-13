{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.Syd.Mutation.Driver.PerSpecPlanSpec (spec) where

import Autodocodec (encodeJSONViaCodec)
import Test.Syd
import Test.Syd.Mutation.Driver.Gen ()
import Test.Syd.Mutation.Driver.ModuleGraph (SourceSide (..))
import Test.Syd.Mutation.Driver.PerSpecPlan
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  describe "ClosurePlan" $ do
    genValidSpec @ClosurePlan
    jsonSpec @ClosurePlan
    it "renders a plan with nothing to build" $
      encodeJSONViaCodec (ClosureNothingToBuild ReachesNoLibraryModule)
        `shouldBe` "{\"nothing-to-build\":\"reaches-no-library-module\"}"
    it "renders a plan to build" $
      pureGoldenLazyByteStringFile
        "test_resources/per-spec/plan.json"
        ( encodeJSONViaCodec
            ( ClosureBuild
                BuildPlan
                  { buildPlanUnits =
                      [ UnitPlan
                          { unitPlanId = "per-spec-library",
                            unitPlanSide = LibrarySide,
                            unitPlanInstrumentation = Instrumented,
                            unitPlanDependsOn = [],
                            unitPlanFlags = ["-isrc/"],
                            unitPlanTargets = ["A"]
                          }
                      ],
                    buildPlanExecutable =
                      Just
                        ExecutablePlan
                          { executablePlanName = "suite",
                            executablePlanLinkFlags = ["-package", "base"]
                          }
                  }
            )
        )
