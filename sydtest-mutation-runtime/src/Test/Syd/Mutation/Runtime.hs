{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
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
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (intercalate)
import qualified Data.List as List
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)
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

-- | What an evaluation of an instrumented site has to do.
--
-- The active mutation and the coverage being collected are kept in this one
-- value so that an evaluation reads one 'IORef' to find out.
-- An active mutation takes precedence over coverage collection, which
-- resumes when the mutation is deactivated.
data Mode
  = ModeIdle
  | ModeMutating !Int !(Maybe (IORef IntSet))
  | ModeCovering !(IORef IntSet)

mkMode :: Maybe MutationKey -> Maybe (IORef IntSet) -> Mode
mkMode active coverage = case active of
  Just (MutationKey key) -> ModeMutating key coverage
  Nothing -> maybe ModeIdle ModeCovering coverage

modeActive :: Mode -> Maybe MutationKey
modeActive = \case
  ModeIdle -> Nothing
  ModeMutating key _ -> Just (MutationKey key)
  ModeCovering _ -> Nothing

modeCoverage :: Mode -> Maybe (IORef IntSet)
modeCoverage = \case
  ModeIdle -> Nothing
  ModeMutating _ coverage -> coverage
  ModeCovering coverage -> Just coverage

-- | Initialised from the MUTATION_ACTIVE environment variable at process
-- start; the runner may also call 'setActiveMutation' directly.
{-# NOINLINE modeRef #-}
modeRef :: IORef Mode
modeRef = unsafePerformIO $ do
  env <- lookupEnv "MUTATION_ACTIVE"
  newIORef (mkMode (mutationKey <$> (parseMutationId =<< env)) Nothing)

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
setActiveMutation mid_ =
  atomicModifyIORef' modeRef $ \mode ->
    (mkMode (mutationKey <$> mid_) (modeCoverage mode), ())

-- | Emitted at every mutation site by the plugin.
--
-- When the site's key is the active mutation's, evaluates to @mutated@;
-- otherwise to @original@.
-- When no mutation is active but coverage is being collected, records the
-- site as covered.
--
-- 'NOINLINE' prevents GHC from floating the 'readIORef' on 'modeRef' out of
-- the call site or CSE-ing it across calls.
-- Each 'ifMutation' call must read 'modeRef' afresh so that 'collectCoverage'
-- can start and stop collecting between tests in the coverage phase.
--
-- 'unsafeDupablePerformIO' skips the stack walk 'unsafePerformIO' does on
-- every evaluation to make sure that no two threads run the IO of the same
-- thunk at once.
-- Without it, two threads can both run that IO, and a thread can stop running
-- it at any point and never resume, because another thread finished the
-- thunk first.
-- Neither does harm here.
-- The IO only reads, except for one 'atomicModifyIORef'' that inserts the key
-- into the coverage set.
-- That insert is idempotent, so running it twice is the same as running it
-- once.
-- It is atomic, so a run that stops partway has either inserted the key or
-- left the set as it was, and the thread that finished the thunk instead has
-- inserted the same key.
{-# NOINLINE ifMutation #-}
ifMutation :: MutationKey -> a -> a -> a
ifMutation (MutationKey key) mutated original =
  unsafeDupablePerformIO $ do
    mode <- readIORef modeRef
    case mode of
      ModeIdle -> pure original
      -- Choosing in IO, instead of returning an if-expression, avoids
      -- allocating a thunk for it on every evaluation.
      ModeMutating active _ ->
        if active == key then pure mutated else pure original
      ModeCovering coverage -> do
        -- Almost every evaluation is of a site that is already covered,
        -- so look before paying for an atomic update.
        covered <- readIORef coverage
        unless (IntSet.member key covered) $
          atomicModifyIORef' coverage (\c -> (IntSet.insert key c, ()))
        pure original

-- | Run @action@ and return the keys of the mutation sites it evaluated.
--
-- Collection stops when the action finishes, even if it throws.
collectCoverage :: IO a -> IO (a, Set MutationKey)
collectCoverage action = do
  coverage <- newIORef IntSet.empty
  let setCoverage :: Maybe (IORef IntSet) -> IO ()
      setCoverage c =
        atomicModifyIORef' modeRef $ \mode -> (mkMode (modeActive mode) c, ())
  result <- (setCoverage (Just coverage) >> action) `finally` setCoverage Nothing
  covered <- readIORef coverage
  pure (result, Set.fromDistinctAscList (map MutationKey (IntSet.toAscList covered)))
