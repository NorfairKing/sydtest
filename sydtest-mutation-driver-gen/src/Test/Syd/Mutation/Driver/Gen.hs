{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | 'GenValid' instances for the sydtest-mutation-driver settings
-- types.  Lives in a separate package so the generators aren't
-- compiled into the executable.
module Test.Syd.Mutation.Driver.Gen () where

import Data.Either (isRight)
import Data.GenValidity
import Data.GenValidity.Containers ()
import Data.GenValidity.Path ()
import Data.GenValidity.Text ()
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Test.QuickCheck
import Test.Syd.Mutation.Driver.ModuleGraph
import Test.Syd.Mutation.Driver.OptParse
import Test.Syd.Mutation.Driver.PerSpecAggregate (AggregateOutcome (..))
import Test.Syd.Mutation.Driver.PerSpecPlan

instance Validity SuiteConfig

instance GenValid SuiteConfig

instance Validity SuitePkgSpec

instance GenValid SuitePkgSpec

instance Validity MutationDriverSettings

instance GenValid MutationDriverSettings

instance Validity CoverageSettings

instance GenValid CoverageSettings

instance Validity DiffSource

instance GenValid DiffSource

instance Validity DiffSettings

instance GenValid DiffSettings

instance Validity ModuleName where
  validate (ModuleName t) =
    declare "is a module name" (isRight (parseModuleName t))

instance GenValid ModuleName where
  genValid = do
    let genComponent = do
          h <- elements ['A' .. 'Z']
          rest <- listOf (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "_'"))
          pure (h : rest)
    components <- listOf1 (resize 4 genComponent)
    pure (ModuleName (T.pack (List.intercalate "." components)))
  shrinkValid = filter isValid . map ModuleName . shrinkValid . moduleNameText

instance Validity SourceSide

instance GenValid SourceSide

instance Validity SourceFile

instance GenValid SourceFile

instance Validity ModuleNode

instance GenValid ModuleNode

instance Validity ModuleGraph

-- | Imports point at other modules of the graph, as they do in what GHC
-- reports, so that closures are more than their roots.
instance GenValid ModuleGraph where
  genValid = do
    names <- Set.toList <$> genValid
    let genNode :: Gen ModuleNode
        genNode = ModuleNode <$> genValid <*> (Set.fromList <$> sublistOf names)
    nodes <- mapM (\n -> (,) n <$> genNode) names
    pure (ModuleGraph (Map.fromList nodes))
  shrinkValid = shrinkValidStructurally

instance Validity ClosurePlan

instance GenValid ClosurePlan

instance Validity NothingToBuild

instance GenValid NothingToBuild

instance Validity BuildPlan

instance GenValid BuildPlan

instance Validity UnitPlan

instance GenValid UnitPlan

instance Validity Instrumentation

instance GenValid Instrumentation

instance Validity ExecutablePlan

instance GenValid ExecutablePlan

instance Validity AggregateOutcome

instance GenValid AggregateOutcome
