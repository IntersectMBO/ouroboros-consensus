{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -O2 #-}

-- That -O2 pragma saves ~6% allocation per point evicted from the
-- LeiosTxCacheIndex.

-- | A mutable, salted open-addressing hash table for the Leios tx cache: linear
-- probing with backward-shift (tombstone-free) deletion, a salted SipHash-2-4,
-- and a separate occupancy bitset, mapping a 32-byte key to a 'Word64' value.
--
-- The backing store is a 'MutableByteArray' (via "Data.Primitive"): GHC-owned,
-- so its lifetime is GC-managed and its footprint shows up in the RTS stats,
-- but as a large byte object the collector never traces into it or copies it —
-- contiguous and off to the side, but still accounted for. Entries are five
-- 'Word64's each (four key words + one value); occupancy is one bit per bucket.
--
-- The key is four 'Word64's ('Key'), so there is no per-key heap object and both
-- hashing and equality read the words directly.
module Ouroboros.Consensus.Leios.TxCache.Optimized.MutableHashTable
  ( MutableHashTable
  , ExnMutableHashTable (..)
  , Key (..)
  , new
  , insert
  , alter
  , lookup
  , delete
  , size
  , capacity
  , siphash24
  , homeBucket
  , checkInvariants
  ) where

import Control.Exception (Exception (..), throw)
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Bits
import Data.Primitive.ByteArray
  ( MutableByteArray
  , fillByteArray
  , newByteArray
  , readByteArray
  , writeByteArray
  )
import Data.Primitive.MutVar (MutVar, modifyMutVar', newMutVar, readMutVar)
import qualified Data.Set as Set
import Data.Word (Word64)
import Prelude hiding (lookup)

-- | A failure of the Leios tx cache's hash table. A mutating operation may
-- already have changed the table, so the node's rethrow policy treats these
-- exceptions as fatal rather than letting other peers keep using the cache.
data ExnMutableHashTable
  = InvalidTableShift !Int
  | -- | The table's capacity.
    TableFull !Int
  | -- | The table's capacity.
    BackshiftDidNotTerminate !Int
  deriving (Eq, Show)

instance Exception ExnMutableHashTable where
  displayException = \case
    InvalidTableShift nshift ->
      "MutableHashTable.new: shift " <> show nshift <> " is outside the safe allocation range"
    TableFull cap ->
      "MutableHashTable.insert: table full (capacity " <> show cap <> ")"
    BackshiftDidNotTerminate cap ->
      "MutableHashTable.delete: backshift did not terminate (capacity " <> show cap <> ")"

-- | A 32-byte key as four 'Word64's.
data Key
  = Key
      {-# UNPACK #-} !Word64
      {-# UNPACK #-} !Word64
      {-# UNPACK #-} !Word64
      {-# UNPACK #-} !Word64
  deriving (Eq, Ord, Show)

data MutableHashTable s = MutableHashTable
  { mhtCap :: !Int
  -- ^ capacity, a power of two
  , mhtMask :: !Int
  -- ^ @mhtCap - 1@
  , mhtEntries :: !(MutableByteArray s)
  -- ^ @mhtCap * 5@ words: entry @i@ is words @[i*5 .. i*5+3]@ (key) then @i*5+4@ (value)
  , mhtOccupied :: !(MutableByteArray s)
  -- ^ @mhtCap \`div\` 64@ words: one bit per bucket (recall @6 = log_2 64@).
  , mhtK0 :: !Word64
  , mhtK1 :: !Word64
  , mhtSize :: !(MutVar s Int)
  }

-- | Allocate a table of @2 ^ nshift@ buckets with the given 128-bit salt.
-- The shift must be at least 6 and leave room for all 40-byte entries in a
-- signed Int. Feed a securely-random salt: keys are adversarial.
new :: PrimMonad m => Int -> Word64 -> Word64 -> m (MutableHashTable (PrimState m))
{-# SPECIALIZE new :: Int -> Word64 -> Word64 -> IO (MutableHashTable (PrimState IO)) #-}
new nshift k0 k1
  | nshift < 6 || nshift >= finiteBitSize (0 :: Int) - 6 =
      throw (InvalidTableShift nshift)
  | otherwise = do
      let cap = 1 `unsafeShiftL` nshift
          occWords = cap `unsafeShiftR` 6
      entries <- newByteArray (cap * 5 * 8)
      occupied <- newByteArray (occWords * 8)
      fillByteArray occupied 0 (occWords * 8) 0
      szRef <- newMutVar 0
      pure
        MutableHashTable
          { mhtCap = cap
          , mhtMask = cap - 1
          , mhtEntries = entries
          , mhtOccupied = occupied
          , mhtK0 = k0
          , mhtK1 = k1
          , mhtSize = szRef
          }

capacity :: MutableHashTable s -> Int
capacity = mhtCap

size :: PrimMonad m => MutableHashTable (PrimState m) -> m Int
{-# SPECIALIZE size :: MutableHashTable (PrimState IO) -> IO Int #-}
size = readMutVar . mhtSize

{-------------------------------------------------------------------------------
  Occupancy bitset
-------------------------------------------------------------------------------}

isOccupied :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> m Bool
{-# SPECIALIZE isOccupied :: MutableHashTable (PrimState IO) -> Int -> IO Bool #-}
isOccupied ht i = do
  w <- readByteArray (mhtOccupied ht) (i `unsafeShiftR` 6)
  pure $ testBit (w :: Word64) (i .&. 63)

setOccupied :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> m ()
{-# SPECIALIZE setOccupied :: MutableHashTable (PrimState IO) -> Int -> IO () #-}
setOccupied ht i = do
  let j = i `unsafeShiftR` 6
  w <- readByteArray (mhtOccupied ht) j
  writeByteArray (mhtOccupied ht) j (setBit (w :: Word64) (i .&. 63))

clearOccupied :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> m ()
{-# SPECIALIZE clearOccupied :: MutableHashTable (PrimState IO) -> Int -> IO () #-}
clearOccupied ht i = do
  let j = i `unsafeShiftR` 6
  w <- readByteArray (mhtOccupied ht) j
  writeByteArray (mhtOccupied ht) j (clearBit (w :: Word64) (i .&. 63))

{-------------------------------------------------------------------------------
  Entry access
-------------------------------------------------------------------------------}

readKey :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> m Key
{-# SPECIALIZE readKey :: MutableHashTable (PrimState IO) -> Int -> IO Key #-}
readKey ht i = do
  let j = i * 5
  Key
    <$> readByteArray (mhtEntries ht) j
    <*> readByteArray (mhtEntries ht) (j + 1)
    <*> readByteArray (mhtEntries ht) (j + 2)
    <*> readByteArray (mhtEntries ht) (j + 3)

writeKey :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> Key -> m ()
{-# SPECIALIZE writeKey :: MutableHashTable (PrimState IO) -> Int -> Key -> IO () #-}
writeKey ht i (Key a b c d) = do
  let j = i * 5
  writeByteArray (mhtEntries ht) j a
  writeByteArray (mhtEntries ht) (j + 1) b
  writeByteArray (mhtEntries ht) (j + 2) c
  writeByteArray (mhtEntries ht) (j + 3) d

readVal :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> m Word64
{-# SPECIALIZE readVal :: MutableHashTable (PrimState IO) -> Int -> IO Word64 #-}
readVal ht i = readByteArray (mhtEntries ht) (i * 5 + 4)

writeVal :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> Word64 -> m ()
{-# SPECIALIZE writeVal :: MutableHashTable (PrimState IO) -> Int -> Word64 -> IO () #-}
writeVal ht i = writeByteArray (mhtEntries ht) (i * 5 + 4)

{-------------------------------------------------------------------------------
  SipHash-2-4, unrolled for a 32-byte (4-word) key
-------------------------------------------------------------------------------}

-- | The four-word SipHash state: an isomorph of 'Key', kept distinct and used as
-- the input and output of 'sipround'\/'compress' so the rounds thread unboxed
-- words rather than a boxed 4-tuple.
data SIP
  = SIP
      {-# UNPACK #-} !Word64
      {-# UNPACK #-} !Word64
      {-# UNPACK #-} !Word64
      {-# UNPACK #-} !Word64

rotl :: Word64 -> Int -> Word64
rotl x b = (x `unsafeShiftL` b) .|. (x `unsafeShiftR` (64 - b))

sipround :: SIP -> SIP
sipround (SIP v0 v1 v2 v3) =
  let v0a = v0 + v1
      v1a = rotl v1 13 `xor` v0a
      v0b = rotl v0a 32
      v2a = v2 + v3
      v3a = rotl v3 16 `xor` v2a
      v0c = v0b + v3a
      v3b = rotl v3a 21 `xor` v0c
      v2b = v2a + v1a
      v1b = rotl v1a 17 `xor` v2b
      v2c = rotl v2b 32
   in SIP v0c v1b v2c v3b

-- | Absorb one message word: @v3 ^= m; SIPROUND; SIPROUND; v0 ^= m@.
compress :: Word64 -> SIP -> SIP
compress m (SIP v0 v1 v2 v3) =
  let !(SIP a0 a1 a2 a3) = sipround (SIP v0 v1 v2 (v3 `xor` m))
      !(SIP b0 b1 b2 b3) = sipround (SIP a0 a1 a2 a3)
   in SIP (b0 `xor` m) b1 b2 b3

-- | Raw SipHash-2-4 of the four-word (32-byte) key under the 128-bit salt
-- @(k0, k1)@. Exposed for validation against the published SipHash-2-4 test
-- vectors; 'hashKey' just reduces this to a bucket index.
{-# INLINE siphash24 #-}
siphash24 :: Word64 -> Word64 -> Key -> Word64
siphash24 k0 k1 (Key m0 m1 m2 m3) = g0 `xor` g1 `xor` g2 `xor` g3
 where
  s0 =
    SIP
      (0x736f6d6570736575 `xor` k0)
      (0x646f72616e646f6d `xor` k1)
      (0x6c7967656e657261 `xor` k0)
      (0x7465646279746573 `xor` k1)
  absorbed = compress m3 (compress m2 (compress m1 (compress m0 s0)))
  !(SIP p0 p1 p2 p3) = compress (32 `unsafeShiftL` 56) absorbed
  -- finalization: v2 ^= 0xff; SIPROUND x4
  !(SIP g0 g1 g2 g3) =
    sipround (sipround (sipround (sipround (SIP p0 p1 (p2 `xor` 0xff) p3))))

-- | The home bucket a key hashes to in a table whose mask is @cap - 1@, under the
-- 128-bit salt. Exposed so tests can construct colliding keys (a shared home).
{-# INLINE homeBucket #-}
homeBucket :: Int -> Word64 -> Word64 -> Key -> Int
homeBucket mask k0 k1 key = fromIntegral (folded .&. fromIntegral mask)
 where
  h64 = siphash24 k0 k1 key
  folded = h64 `xor` (h64 `unsafeShiftR` 32)

hashKey :: MutableHashTable s -> Key -> Int
hashKey ht = homeBucket (mhtMask ht) (mhtK0 ht) (mhtK1 ht)

{-------------------------------------------------------------------------------
  Operations
-------------------------------------------------------------------------------}

-- | A key's current position, the first free position in its probe run, or
-- the absence of both in a completely full table.
data Probe = Found !Int | Empty !Int | Full

-- Consume the result in place, so inlining removes the intermediate Probe.
probe :: PrimMonad m => MutableHashTable (PrimState m) -> Key -> (Probe -> m a) -> m a
{-# INLINE probe #-}
probe ht key done = go 0 (hashKey ht key)
 where
  cap = mhtCap ht
  mask = mhtMask ht
  go !steps !i
    | steps >= cap = done Full
    | otherwise = do
        occ <- isOccupied ht i
        if not occ
          then done (Empty i)
          else do
            k <- readKey ht i
            if k == key
              then done (Found i)
              else go (steps + 1) ((i + 1) .&. mask)

insertAt :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> Key -> Word64 -> m ()
{-# INLINE insertAt #-}
insertAt ht i key val = do
  writeKey ht i key
  writeVal ht i val
  setOccupied ht i
  modifyMutVar' (mhtSize ht) (+ 1)

-- | Insert or overwrite. Throws 'TableFull' if no bucket is available for a new key.
insert :: PrimMonad m => MutableHashTable (PrimState m) -> Key -> Word64 -> m ()
{-# SPECIALIZE insert :: MutableHashTable (PrimState IO) -> Key -> Word64 -> IO () #-}
insert ht key val =
  probe ht key $ \case
    Found i -> writeVal ht i val
    Empty i -> insertAt ht i key val
    Full -> throw (TableFull (mhtCap ht))

lookup :: PrimMonad m => MutableHashTable (PrimState m) -> Key -> m (Maybe Word64)
{-# SPECIALIZE lookup :: MutableHashTable (PrimState IO) -> Key -> IO (Maybe Word64) #-}
lookup ht key =
  probe ht key $ \case
    Found i -> Just <$> readVal ht i
    Empty _ -> pure Nothing
    Full -> pure Nothing

-- | Probe once, replace or delete the current value, and return its old value.
-- A missing key is inserted when the function returns 'Just'. Throws 'TableFull'
-- only when inserting a missing key into a full table. The function must be total.
alter ::
  PrimMonad m =>
  MutableHashTable (PrimState m) ->
  Key ->
  (Maybe Word64 -> Maybe Word64) ->
  m (Maybe Word64)
{-# INLINE alter #-}
{-# SPECIALIZE alter ::
  MutableHashTable (PrimState IO) -> Key -> (Maybe Word64 -> Maybe Word64) -> IO (Maybe Word64)
  #-}
alter ht key f =
  probe ht key $ \case
    Found i -> do
      old <- readVal ht i
      case f (Just old) of
        Nothing -> deleteAt ht i
        Just val | val == old -> pure ()
        Just val -> writeVal ht i val
      pure (Just old)
    Empty i -> do
      case f Nothing of
        Nothing -> pure ()
        Just val -> insertAt ht i key val
      pure Nothing
    Full -> case f Nothing of
      Nothing -> pure Nothing
      Just _ -> throw (TableFull (mhtCap ht))

-- | Delete with backward-shift: after clearing the bucket, pull following entries
-- back toward their ideal index so no tombstone is left behind. Returns whether
-- the key was present. Throws 'BackshiftDidNotTerminate' if the shift cannot
-- finish within one traversal of the table.
delete :: PrimMonad m => MutableHashTable (PrimState m) -> Key -> m Bool
{-# SPECIALIZE delete :: MutableHashTable (PrimState IO) -> Key -> IO Bool #-}
delete ht key =
  probe ht key $ \case
    Found i -> deleteAt ht i >> pure True
    Empty _ -> pure False
    Full -> pure False

deleteAt :: PrimMonad m => MutableHashTable (PrimState m) -> Int -> m ()
{-# SPECIALIZE deleteAt :: MutableHashTable (PrimState IO) -> Int -> IO () #-}
deleteAt ht i = do
  clearOccupied ht i
  modifyMutVar' (mhtSize ht) (subtract 1)
  goShift 0 i ((i + 1) .&. mask)
 where
  cap = mhtCap ht
  mask = mhtMask ht

  goShift !steps !cur !nxt
    | steps >= cap = throw (BackshiftDidNotTerminate cap)
    | otherwise = do
        occ <- isOccupied ht nxt
        if not occ
          then pure ()
          else do
            k <- readKey ht nxt
            let ideal = hashKey ht k
                distCur = (cur - ideal) .&. mask
                distNxt = (nxt - ideal) .&. mask
            if distCur < distNxt
              then do
                v <- readVal ht nxt
                writeKey ht cur k
                writeVal ht cur v
                setOccupied ht cur
                clearOccupied ht nxt
                goShift (steps + 1) nxt ((nxt + 1) .&. mask)
              else goShift (steps + 1) cur ((nxt + 1) .&. mask)

-- | Verify the table's representation invariants (for testing); returns a
-- description of the first violation, or 'Nothing' when well-formed:
--
--   * the occupancy bitset's population equals the 'size' counter;
--   * no key occupies two buckets;
--   * every occupied key lies on an unbroken probe run from its home bucket — no
--     empty bucket between a key's home index and where it is stored, the invariant
--     linear-probing 'lookup' and backward-shift 'delete' rely on.
checkInvariants :: PrimMonad m => MutableHashTable (PrimState m) -> m (Maybe String)
checkInvariants ht = do
  sz <- size ht
  flags <- mapM (isOccupied ht) [0 .. cap - 1]
  let occupied = [i | (i, True) <- zip [0 .. cap - 1] flags]
  keys <- mapM (readKey ht) occupied
  gap <- firstGap (zip occupied keys)
  pure $
    if length occupied /= sz
      then Just ("occupancy " ++ show (length occupied) ++ " /= size " ++ show sz)
      else case firstDup Set.empty keys of
        Just k -> Just ("key occupies two buckets: " ++ show k)
        Nothing -> gap
 where
  cap = mhtCap ht
  mask = mhtMask ht

  firstDup _ [] = Nothing
  firstDup seen (k : ks)
    | k `Set.member` seen = Just k
    | otherwise = firstDup (Set.insert k seen) ks

  firstGap [] = pure Nothing
  firstGap ((i, k) : rest) = walk home
   where
    home = hashKey ht k
    walk j
      | j == i = firstGap rest
      | otherwise = do
          o <- isOccupied ht j
          if o
            then walk ((j + 1) .&. mask)
            else
              pure . Just $
                "probe-chain gap: bucket "
                  ++ show i
                  ++ " (home "
                  ++ show home
                  ++ ") has empty bucket "
                  ++ show j
                  ++ " before it"
