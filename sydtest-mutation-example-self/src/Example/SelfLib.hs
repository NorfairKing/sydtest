module Example.SelfLib
  ( inRange,
  )
where

-- | Whether the last argument lies between the first two, both included.
--
-- This package's own test suite is what kills every mutation of it.
-- @sydtest-mutation-example-self-client@ tests it too, but not enough to kill
-- them all, so the mutation check of this package fails when its own test
-- suite is not run.
inRange :: Int -> Int -> Int -> Bool
inRange lo hi x = lo <= x && x <= hi
