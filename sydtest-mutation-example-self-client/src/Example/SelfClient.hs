module Example.SelfClient
  ( exampleBounds,
  )
where

-- | Bounds for the client's test of 'Example.SelfLib.inRange'.
--
-- The package has a library so that building it installs something, as the
-- release set builds every package of this repository.
exampleBounds :: (Int, Int)
exampleBounds = (0, 10)
