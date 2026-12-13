{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | 'GenValid' instances for the sydtest-mutation-driver settings
-- types.  Lives in a separate package so the generators aren't
-- compiled into the executable.
module Test.Syd.Mutation.Driver.Gen () where

import Data.GenValidity
import Data.GenValidity.Containers ()
import Data.GenValidity.Path ()
import Data.GenValidity.Text ()
import Test.Syd.Mutation.Driver.Dynamic
import Test.Syd.Mutation.Driver.OptParse

instance Validity DynamicContext

instance GenValid DynamicContext

instance Validity SpecExe

instance GenValid SpecExe

instance Validity CoveragePlanConfig

instance GenValid CoveragePlanConfig

instance Validity TestCoverage

instance GenValid TestCoverage

instance Validity SpecCoverage

instance GenValid SpecCoverage

instance Validity MutationPlanConfig

instance GenValid MutationPlanConfig

instance Validity MutationTask

instance GenValid MutationTask

instance Validity Verdict

instance GenValid Verdict

instance Validity VerdictEntry

instance GenValid VerdictEntry

instance Validity AggregateConfig

instance GenValid AggregateConfig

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
