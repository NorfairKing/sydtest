{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | A growable set of 'Int's that many threads can insert into at once,
-- for recording which mutation sites were evaluated.
--
-- Coverage collection inserts at every evaluation of an instrumented site,
-- and nearly every insert is of a key that is already in the set, so a lookup
-- of a present key is what this is built to make cheap: one hash, usually one
-- array read and one comparison, and no allocation.
--
-- It is an open-addressing table with linear probing over a mutable byte
-- array, where an empty slot holds zero.
-- Inserts claim an empty slot with a compare-and-swap, so concurrent inserts
-- of the same key cannot both claim a slot.
--
-- Inserts run under 'System.IO.Unsafe.unsafeDupablePerformIO', so an insert
-- can stop at any point and never resume.
-- No such stop loses a key or breaks the table:
-- a key is in the set from the compare-and-swap that claims its slot on,
-- and a stop before that leaves the table as it was;
-- a stop before the count of occupied slots is increased only delays growth,
-- and a full table grows whatever the count says;
-- a stop during growth discards a table no other thread has seen.
module Test.Syd.Mutation.KeySet
  ( KeySet,
    newKeySet,
    insertKeySet,
    keySetToIntSet,
  )
where

import Control.Monad (when)
import Data.Bits (shiftL, shiftR, (.&.))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import GHC.Exts
  ( Int (I#),
    Int#,
    MutableByteArray#,
    RealWorld,
    andI#,
    casIntArray#,
    fetchAddIntArray#,
    getSizeofMutableByteArray#,
    int2Word#,
    isTrue#,
    newByteArray#,
    readIntArray#,
    readMutVar#,
    sameMutableByteArray#,
    setByteArray#,
    timesWord#,
    uncheckedShiftRL#,
    word2Int#,
    writeIntArray#,
    (-#),
    (/=#),
    (==#),
  )
import GHC.IO (IO (..), unIO)
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))

newtype KeySet = KeySet (IORef Table)

-- | A table that is full enough is replaced by one twice its size rather than
-- grown in place, because an insert that races with the copy could otherwise
-- be lost.
-- The tables it replaced are kept, and the set's contents are the union of
-- all of them; an insert that only reached a replaced table is still in that
-- union, and a lookup that misses because of it only inserts again.
data Table = Table
  { tableSlots :: !Slots,
    tableLogCapacity :: !Int,
    tableReplaced :: ![Slots]
  }

-- | @capacity@ key slots, then a flag for whether the key zero is present
-- (zero marks an empty slot, so it cannot be stored in one), then the number
-- of occupied key slots.
data Slots = Slots (MutableByteArray# RealWorld)

newKeySet :: IO KeySet
newKeySet = do
  let logCapacity = 10
  slots <- newSlots logCapacity
  KeySet
    <$> newIORef
      Table
        { tableSlots = slots,
          tableLogCapacity = logCapacity,
          tableReplaced = []
        }

-- | Inlined so that the common case, a key that is already in its home slot,
-- costs no call.
--
-- That case is written with primops rather than the helpers below so that it
-- stays cheap without optimisation too, as in development builds: there,
-- every 'IO' bind and every arithmetic operation on a boxed 'Int' would be a
-- call through a dictionary.
{-# INLINE insertKeySet #-}
insertKeySet :: KeySet -> Int -> IO ()
insertKeySet keySet@(KeySet (IORef (STRef ref))) key@(I# key#) =
  IO
    ( \s0 -> case readMutVar# ref s0 of
        (# s1, table #) -> case table of
          Table {tableSlots = Slots slots, tableLogCapacity = I# logCapacity} ->
            let home = homeSlot# logCapacity key#
             in case readIntArray# slots home s1 of
                  (# s2, present #) ->
                    if isTrue# ((present ==# key#) `andI#` (key# /=# 0#))
                      then (# s2, () #)
                      else unIO (insertSlow keySet table key (I# home)) s2
    )

insertSlow :: KeySet -> Table -> Int -> Int -> IO ()
insertSlow keySet table key home = do
  let slots = tableSlots table
  let capacity = 1 `shiftL` tableLogCapacity table
  let mask = capacity - 1
  let probe :: Int -> Int -> IO ()
      probe i probed
        | probed >= capacity = do
            grow keySet table
            insertKeySet keySet key
        | otherwise = do
            present <- readSlot slots i
            if present == key
              then pure ()
              else
                if present /= 0
                  then probe ((i + 1) .&. mask) (probed + 1)
                  else do
                    previous <- casSlot slots i 0 key
                    if previous == 0
                      then do
                        occupied <- fetchAddSlot slots (capacity + 1) 1
                        when (2 * (occupied + 1) > capacity) $ grow keySet table
                      else
                        if previous == key
                          then pure ()
                          else probe ((i + 1) .&. mask) (probed + 1)
  if key == 0
    then writeSlot slots capacity 1
    else probe home 0

-- | Fibonacci hashing: the top bits of the key times the golden ratio.
--
-- Keys are hashes already, but the low bits of FNV-1a are not mixed well
-- enough to index by directly.
homeSlot :: Int -> Int -> Int
homeSlot (I# logCapacity) (I# key) = I# (homeSlot# logCapacity key)

homeSlot# :: Int# -> Int# -> Int#
homeSlot# logCapacity key =
  word2Int#
    ( uncheckedShiftRL#
        (timesWord# (int2Word# key) 11400714819323198485##)
        (64# -# logCapacity)
    )

-- | Replace @table@ with one twice its size, unless another thread already
-- replaced it.
grow :: KeySet -> Table -> IO ()
grow (KeySet ref) table = do
  let logCapacity = tableLogCapacity table + 1
  bigger <- newSlots logCapacity
  keys <- slotsKeys (tableSlots table)
  mapM_ (insertFresh logCapacity bigger) (IntSet.toList keys)
  atomicModifyIORef' ref $ \current ->
    if sameSlots (tableSlots current) (tableSlots table)
      then
        ( Table
            { tableSlots = bigger,
              tableLogCapacity = logCapacity,
              tableReplaced = tableSlots current : tableReplaced current
            },
          ()
        )
      else (current, ())

-- | Insert into slots no other thread can see yet, so without a
-- compare-and-swap.
insertFresh :: Int -> Slots -> Int -> IO ()
insertFresh logCapacity slots key = do
  let capacity = 1 `shiftL` logCapacity
  let mask = capacity - 1
  let probe :: Int -> IO ()
      probe i = do
        present <- readSlot slots i
        if present == 0
          then do
            writeSlot slots i key
            _ <- fetchAddSlot slots (capacity + 1) 1
            pure ()
          else probe ((i + 1) .&. mask)
  if key == 0
    then writeSlot slots capacity 1
    else probe (homeSlot logCapacity key)

keySetToIntSet :: KeySet -> IO IntSet
keySetToIntSet (KeySet ref) = do
  table <- readIORef ref
  IntSet.unions <$> mapM slotsKeys (tableSlots table : tableReplaced table)

slotsKeys :: Slots -> IO IntSet
slotsKeys slots = do
  capacity <- slotsCapacity slots
  stored <- mapM (readSlot slots) [0 .. capacity - 1]
  zeroPresent <- readSlot slots capacity
  pure $
    IntSet.fromList $
      (if zeroPresent /= 0 then (0 :) else id) (filter (/= 0) stored)

newSlots :: Int -> IO Slots
newSlots logCapacity =
  let !(I# bytes) = ((1 `shiftL` logCapacity) + 2) * 8
   in IO $ \s0 -> case newByteArray# bytes s0 of
        (# s1, arr #) -> case setByteArray# arr 0# bytes 0# s1 of
          s2 -> (# s2, Slots arr #)

slotsCapacity :: Slots -> IO Int
slotsCapacity (Slots arr) = IO $ \s0 -> case getSizeofMutableByteArray# arr s0 of
  (# s1, bytes #) -> (# s1, (I# bytes `shiftR` 3) - 2 #)

sameSlots :: Slots -> Slots -> Bool
sameSlots (Slots a) (Slots b) = isTrue# (sameMutableByteArray# a b)

readSlot :: Slots -> Int -> IO Int
readSlot (Slots arr) (I# i) = IO $ \s0 -> case readIntArray# arr i s0 of
  (# s1, v #) -> (# s1, I# v #)

writeSlot :: Slots -> Int -> Int -> IO ()
writeSlot (Slots arr) (I# i) (I# v) = IO $ \s0 -> case writeIntArray# arr i v s0 of
  s1 -> (# s1, () #)

-- | Returns the slot's value before the swap, which equals @expected@ exactly
-- when the swap happened.
casSlot :: Slots -> Int -> Int -> Int -> IO Int
casSlot (Slots arr) (I# i) (I# expected) (I# new) = IO $ \s0 ->
  case casIntArray# arr i expected new s0 of
    (# s1, previous #) -> (# s1, I# previous #)

-- | Returns the slot's value before the addition.
fetchAddSlot :: Slots -> Int -> Int -> IO Int
fetchAddSlot (Slots arr) (I# i) (I# n) = IO $ \s0 ->
  case fetchAddIntArray# arr i n s0 of
    (# s1, previous #) -> (# s1, I# previous #)
