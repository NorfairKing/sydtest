{-# OPTIONS_GHC -O1 -fno-full-laziness #-}

-- | Optimised, but with full laziness off, so it must compile.
module FullLazinessOff (answer) where

answer :: Int -> Int
answer n = n + 42
