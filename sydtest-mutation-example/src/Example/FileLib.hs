{-# LANGUAGE TemplateHaskell #-}

-- | A module that reads a file of its package while it compiles, by a path
-- relative to the package's directory, as Template Haskell that embeds
-- templates does, and that uses the Paths_ module Cabal generates.
module Example.FileLib (greeting, isGreeting, versionString) where

import Data.Version (showVersion)
import Language.Haskell.TH.Syntax (addDependentFile, lift, runIO)
import Paths_sydtest_mutation_example (version)

greeting :: String
greeting =
  $( do
       addDependentFile "data/greeting.txt"
       contents <- runIO (readFile "data/greeting.txt")
       lift contents
   )

isGreeting :: String -> Bool
isGreeting s = s == greeting

versionString :: String
versionString = showVersion version
