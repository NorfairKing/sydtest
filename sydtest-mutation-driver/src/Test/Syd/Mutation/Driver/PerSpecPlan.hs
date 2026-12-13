{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | What a closure of a per-spec mutation check holds besides its sources:
-- whether there is anything to build at all, and if so, how GHC compiles it.
--
-- @per-spec-closures@ decides it and writes it; @per-spec-build@,
-- @per-spec-report@ and @per-spec-aggregate@ read it.
module Test.Syd.Mutation.Driver.PerSpecPlan
  ( ClosurePlan (..),
    NothingToBuild (..),
    BuildPlan (..),
    UnitPlan (..),
    Instrumentation (..),
    ExecutablePlan (..),
    closurePlanRelFile,
    readClosurePlan,
    writeClosurePlan,
  )
where

import Autodocodec
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Path
import Path.IO (ensureDir)
import System.Exit (die)
import Test.Syd.Mutation.Driver.ModuleGraph (SourceSide (..))

-- | What to do with one closure.
data ClosurePlan
  = ClosureNothingToBuild !NothingToBuild
  | ClosureBuild !BuildPlan
  deriving (Show, Eq, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via (Autodocodec ClosurePlan)

instance HasCodec ClosurePlan where
  codec =
    dimapCodec
      (either ClosureNothingToBuild ClosureBuild)
      ( \case
          ClosureNothingToBuild n -> Left n
          ClosureBuild b -> Right b
      )
      ( disjointEitherCodec
          (object "NothingToBuild" (requiredField "nothing-to-build" "Why there is nothing to build"))
          (object "Build" (requiredField "build" "How to build the closure"))
      )

-- | Why a closure has nothing to build.
-- A spec with nothing to build cannot cover a mutation, so it has no report.
data NothingToBuild
  = -- | The file is not one of the specs the suite's main finds.
    NotASpecOfTheSuite
  | -- | The spec imports none of the library's modules, directly or not.
    ReachesNoLibraryModule
  | -- | Every library module is imported by some spec.
    EveryLibraryModuleIsReached
  deriving (Show, Eq, Ord, Generic)

instance HasCodec NothingToBuild where
  codec =
    stringConstCodec
      ( (NotASpecOfTheSuite, "not-a-spec-of-the-suite")
          :| [ (ReachesNoLibraryModule, "reaches-no-library-module"),
               (EveryLibraryModuleIsReached, "every-library-module-is-reached")
             ]
      )

data BuildPlan = BuildPlan
  { -- | The home units to compile together, each with the modules of the
    -- closure that belong to it.
    buildPlanUnits :: ![UnitPlan],
    -- | The test suite to link from them, if any.
    buildPlanExecutable :: !(Maybe ExecutablePlan)
  }
  deriving (Show, Eq, Generic)

instance HasCodec BuildPlan where
  codec =
    object "BuildPlan" $
      BuildPlan
        <$> requiredField "units" "The home units to compile together" .= buildPlanUnits
        <*> optionalField "executable" "The test suite to link" .= buildPlanExecutable

-- | One component, compiled as a GHC home unit.
data UnitPlan = UnitPlan
  { unitPlanId :: !Text,
    -- | Which package's directory the unit's paths are relative to.
    unitPlanSide :: !SourceSide,
    unitPlanInstrumentation :: !Instrumentation,
    -- | The other home units of the plan that it depends on.
    unitPlanDependsOn :: ![Text],
    -- | The component's flags, relative to its package's directory.
    unitPlanFlags :: ![Text],
    -- | Module names, or source files relative to the package's directory.
    unitPlanTargets :: ![Text]
  }
  deriving (Show, Eq, Generic)

instance HasCodec UnitPlan where
  codec =
    object "UnitPlan" $
      UnitPlan
        <$> requiredField "id" "Home unit id" .= unitPlanId
        <*> requiredFieldWith "side" sideCodec "Which package's directory the paths are relative to" .= unitPlanSide
        <*> requiredField "instrumentation" "Whether the mutation plugin instruments the unit" .= unitPlanInstrumentation
        <*> requiredField "depends-on" "Home units it depends on" .= unitPlanDependsOn
        <*> requiredField "flags" "GHC flags" .= unitPlanFlags
        <*> requiredField "targets" "Modules and files to compile" .= unitPlanTargets
    where
      sideCodec :: JSONCodec SourceSide
      sideCodec = stringConstCodec ((LibrarySide, "library") :| [(TestSide, "test")])

data Instrumentation
  = -- | The library under test: the mutation plugin instruments it.
    Instrumented
  | NotInstrumented
  deriving (Show, Eq, Generic)

instance HasCodec Instrumentation where
  codec = stringConstCodec ((Instrumented, "instrumented") :| [(NotInstrumented, "not-instrumented")])

data ExecutablePlan = ExecutablePlan
  { -- | The test suite's name, which is also the executable's.
    executablePlanName :: !Text,
    -- | What GHC needs to link it: every package the units depend on, and
    -- the suite's own options, such as its RTS options.
    executablePlanLinkFlags :: ![Text]
  }
  deriving (Show, Eq, Generic)

instance HasCodec ExecutablePlan where
  codec =
    object "ExecutablePlan" $
      ExecutablePlan
        <$> requiredField "name" "The test suite's name" .= executablePlanName
        <*> requiredField "link-flags" "GHC flags to link with" .= executablePlanLinkFlags

-- | Where a closure's plan is, relative to the closure.
closurePlanRelFile :: Path Rel File
closurePlanRelFile = [relfile|plan.json|]

readClosurePlan :: Path Abs Dir -> IO ClosurePlan
readClosurePlan closureDir = do
  let file = closureDir </> closurePlanRelFile
  contents <- LB.readFile (fromAbsFile file)
  either (\err -> die (unwords ["Could not read", fromAbsFile file ++ ":", err])) pure (Aeson.eitherDecode contents)

writeClosurePlan :: Path Abs Dir -> ClosurePlan -> IO ()
writeClosurePlan closureDir plan = do
  ensureDir closureDir
  LB.writeFile (fromAbsFile (closureDir </> closurePlanRelFile)) (encodeJSONViaCodec plan)
