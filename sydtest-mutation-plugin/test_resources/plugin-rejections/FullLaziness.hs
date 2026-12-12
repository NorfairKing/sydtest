{-# OPTIONS_GHC -O1 #-}

-- | Optimised with full laziness on, so the plugin must refuse it.
module FullLaziness (answer) where

answer :: Int -> Int
answer n = n + 42
