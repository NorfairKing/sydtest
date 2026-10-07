{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | The instances for 'MutationId' that need more than @sydtest-mutation-core@
-- is allowed to depend on.
--
-- They are orphans because instrumented code links against the package that
-- defines 'MutationId' and nothing else may come with it: a package that ends
-- up in that closure cannot be instrumented, because the instrumented build
-- and the runtime would then need two different builds of it.
module Test.Syd.Mutation.Runtime.Instances () where

import Autodocodec
import Data.GenValidity
import Data.GenValidity.Text ()
import qualified Data.Text as T
import Test.QuickCheck (listOf1, suchThat)
import Test.Syd.Mutation.Runtime (MutationId (..))

-- | Says which part is wrong, where 'validMutationId' only says whether one
-- is; the two check the same thing.
instance Validity MutationId where
  validate (MutationId parts) =
    mconcat
      [ declare "the parts list is non-empty" (not (null parts)),
        decorateList parts $ \part ->
          mconcat
            [ declare "the part is non-empty" (not (null part)),
              declare "the part contains no '/'" ('/' `notElem` part)
            ]
      ]

instance GenValid MutationId where
  genValid =
    MutationId
      <$> listOf1 (T.unpack <$> genValidPart)
    where
      genValidPart =
        genValid `suchThat` \t ->
          not (T.null t) && not (T.any (== '/') t)
  shrinkValid (MutationId parts) =
    filter isValid $
      map (MutationId . map T.unpack) (shrinkValid (map T.pack parts))

instance HasCodec MutationId where
  codec = dimapCodec MutationId (\(MutationId parts) -> parts) codec
