{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.Syd.Mutation.Runtime
  ( MutationId (..),
    MutationKey (..),
    mutationKey,
    setActiveMutation,
    parseMutationId,
    renderMutationId,
    ifMutation,
    collectCoverage,
  )
where

import Autodocodec
import Control.Exception (finally)
import Control.Monad (unless)
import Data.Bits (xor)
import Data.Char (ord)
import Data.GenValidity
import Data.GenValidity.Text ()
import Data.IORef
import qualified Data.IntSet as IntSet
import Data.List (intercalate)
import qualified Data.List as List
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Test.QuickCheck (listOf1, suchThat)

-- | Identifies a single mutation site. The format of the strings is chosen by
-- the plugin; the runtime only hashes it into a 'MutationKey'.
--
-- Parts must be non-empty and contain no @\'/\'@: a 'MutationId' is rendered
-- as the slash-separated concatenation of its parts and parsed back by
-- splitting on @\'/\'@. The empty list and empty parts would render to a
-- string that 'parseMutationId' cannot round-trip; @\'/\'@ in a part would
-- be split on parse.
newtype MutationId = MutationId [String]
  deriving (Eq, Ord, Show, Generic)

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

-- | The key an instrumented site is identified by at runtime.
--
-- A 'MutationId' is a list of strings, and every evaluation of an instrumented
-- expression compares its id with the active one, or inserts it into the
-- coverage set.
-- Doing that with strings made gathering coverage several times slower than
-- running the same code without it.
-- A key is compared with one machine-word comparison instead.
--
-- Keys are a hash of the id, so two ids can share a key.
-- The driver knows every id in a run and refuses to run when two of them do;
-- see 'Test.Syd.Mutation.Manifest.mutationKeyIndex'.
newtype MutationKey = MutationKey Int
  deriving (Eq, Ord, Show, Generic)

instance Validity MutationKey

instance GenValid MutationKey where
  genValid = genValidStructurally
  shrinkValid = shrinkValidStructurally

instance HasCodec MutationKey where
  codec = dimapCodec MutationKey (\(MutationKey k) -> k) codec

-- | The key the plugin compiles into a mutation site, and the runtime
-- activates for a mutation.
--
-- The plugin computes it at compile time and the runtime again when a
-- mutation is activated, in another process built by possibly another
-- compiler, so it is a fixed function of the id's characters rather than
-- anything seeded or platform-dependent: FNV-1a, over code points instead of
-- bytes.
mutationKey :: MutationId -> MutationKey
mutationKey mid_ =
  let offsetBasis = 14695981039346656037 :: Word64
      prime = 1099511628211 :: Word64
      step :: Word64 -> Char -> Word64
      step h c = (h `xor` fromIntegral (ord c)) * prime
   in MutationKey (fromIntegral (List.foldl' step offsetBasis (renderMutationId mid_)))

-- | The key of the active mutation, if any.
--
-- Initialised from the MUTATION_ACTIVE environment variable at process start;
-- the runner may also call 'setActiveMutation' directly.
{-# NOINLINE activeMutationKey #-}
activeMutationKey :: IORef (Maybe MutationKey)
activeMutationKey = unsafePerformIO $ do
  env <- lookupEnv "MUTATION_ACTIVE"
  newIORef (mutationKey <$> (parseMutationId =<< env))

-- | Parse a mutation id from the MUTATION_ACTIVE env var format (slash-separated).
--
-- Rejects inputs that would produce an invalid 'MutationId' (e.g. the empty
-- string, or strings containing empty segments).
parseMutationId :: String -> Maybe MutationId
parseMutationId s =
  let mid_ = MutationId (splitOn '/' s)
   in if isValid mid_ then Just mid_ else Nothing
  where
    splitOn _ [] = [""]
    splitOn sep (c : cs)
      | c == sep = "" : splitOn sep cs
      | otherwise = case splitOn sep cs of
          [] -> [[c]]
          (w : ws) -> (c : w) : ws

-- | Render a 'MutationId' as the slash-separated string used in MUTATION_ACTIVE.
renderMutationId :: MutationId -> String
renderMutationId (MutationId parts) = intercalate "/" parts

-- | Set the active mutation. Call this from the runner before each test run.
setActiveMutation :: Maybe MutationId -> IO ()
setActiveMutation = writeIORef activeMutationKey . fmap mutationKey

-- | Emitted at every mutation site by the plugin.
--
-- When the site's key is the active mutation's, evaluates to @mutated@;
-- otherwise to @original@.
-- When no mutation is active but coverage is being collected, records the
-- site as covered.
--
-- 'NOINLINE' prevents GHC from floating the 'readIORef' on 'coverageSlot' out
-- of the call site or CSE-ing it across calls.  Each 'ifMutation' call must
-- read 'coverageSlot' afresh so that 'collectCoverage' can install and
-- uninstall the slot between tests in the coverage phase.  The active
-- mutation is constant within a process (mutations run in separate
-- processes), but the coverage slot is not.
{-# NOINLINE ifMutation #-}
ifMutation :: MutationKey -> a -> a -> a
ifMutation key mutated original =
  unsafePerformIO $ do
    active <- readIORef activeMutationKey
    case active of
      Just activeKey -> pure $ if activeKey == key then mutated else original
      Nothing -> do
        mSlot <- readIORef coverageSlot
        case mSlot of
          Nothing -> pure ()
          Just ref -> do
            let MutationKey k = key
            -- Almost every evaluation is of a site that is already covered,
            -- so look before paying for an atomic update.
            covered <- readIORef ref
            unless (IntSet.member k covered) $
              atomicModifyIORef' ref (\s -> (IntSet.insert k s, ()))
        pure original

-- | Process-global slot for per-test coverage collection.
--
-- When 'Just ref' is installed, every 'ifMutation' call (with no active
-- mutation) inserts its key into @ref@.  Install and remove via
-- 'collectCoverage'.
{-# NOINLINE coverageSlot #-}
coverageSlot :: IORef (Maybe (IORef IntSet.IntSet))
coverageSlot = unsafePerformIO (newIORef Nothing)

-- | Run @action@ and return the keys of the mutation sites it evaluated.
--
-- The slot is cleared when the action finishes, even if it throws.
collectCoverage :: IO a -> IO (a, Set MutationKey)
collectCoverage action = do
  ref <- newIORef IntSet.empty
  result <-
    (writeIORef coverageSlot (Just ref) >> action)
      `finally` writeIORef coverageSlot Nothing
  covered <- readIORef ref
  pure (result, Set.fromDistinctAscList (map MutationKey (IntSet.toAscList covered)))
