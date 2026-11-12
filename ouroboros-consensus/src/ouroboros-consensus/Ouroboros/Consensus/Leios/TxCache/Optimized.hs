{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -O2 #-}

-- | A 'LeiosTxCache' handle backed by the mutable 'HT.MutableHashTable': the
-- counterpart to 'Ouroboros.Consensus.Leios.TxCache.newPureLeiosTxCache'. The
-- txs live in the hash table, each one's state, youngest reference and location
-- packed into a 'Word64' (see 'tagOf', 'youngestOf' and 'locOf'); the small
-- point state stays in maps behind an 'MVar' that also serializes every
-- hash-table access, since each operation holds it while it runs. It behaves as
-- "Ouroboros.Consensus.Leios.TxCache.Reference" does, and is tested against it.
--
-- Where the reference implementation names a point by its 'LeiosPoint', a
-- packed word instead names it by its 'PointId'.
--
-- Only @a = ()@ and @v = 'VersionWord16'@ are supported (the node's
-- instantiation), since the hash table only maps each tx to a bare 'Word64'.
module Ouroboros.Consensus.Leios.TxCache.Optimized
  ( newHashTableLeiosTxCache
  , newHashTableLeiosTxCacheSlowForBenchmark
  , ExnLeiosTxCacheConfig (..)
  , txHashKey
  ) where

import Cardano.Crypto.Hash (hashToBytesShort)
import Cardano.Crypto.Hash.Class (PackedBytes (PackedBytes32), hashToPackedBytes)
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Exception (Exception)
import Control.Monad (foldM, forM_, void, when)
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Bits (bit, complement, testBit, unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import qualified Data.ByteString.Short as SBS
import Data.Foldable (foldl')
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))
import Data.Word (Word64)
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16 (..))
import Ouroboros.Consensus.Leios.TxCache.API
  ( LandedTx (..)
  , LeiosTxCache (..)
  , LeiosTxCacheInsertBodySummary (..)
  , TxArrivalPrior (..)
  , TxState (..)
  , bucketTxArrival
  , maxLeiosPointCount
  )
import qualified Ouroboros.Consensus.Leios.TxCache.Optimized.MutableHashTable as HT
import Ouroboros.Consensus.Leios.Types
  ( EndorserBlock
  , LeiosPoint (..)
  , TxHash
  , TxLocation (..)
  , TxOffset
  , endorserBlockReferences
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace (FetchArrivalBytes)
import Ouroboros.Consensus.Util.IOLike (IOLike (checkIfIO), throwIO)
import qualified Ouroboros.Consensus.Util.NormalForm.StrictMVar as MVar

-- | The 'LeiosPoint' state; the txs are in the hash table.
data HtState = HtState
  { hsPrunedSlot :: !SlotNo
  -- ^ Greatest slot 'evictOlderThan' has pruned to;
  -- 'insertBody' retains no point strictly older. Mirrors 'Ouroboros.Consensus.Leios.TxCache.Reference.prunedSlot'.
  , hsPoints :: !(Map LeiosPoint (RetainedPoint))
  , hsPointsById :: !(IntMap LeiosPoint)
  -- ^ The retained points by 'PointId'.
  --
  -- INVARIANT: the inverse of the ids in 'hsPoints'.
  }

-- | A retained point's id and body.
data RetainedPoint = MkRetainedPoint !PointId !PackedTxHashes

-- | The id of a retained point, in @[0, 'maxLeiosPointCount')@, so that it fits
-- a packed word's 7-bit fields. A point holds it while it is retained.
newtype PointId = MkPointId Int

unPointId :: PointId -> Int
unPointId (MkPointId i) = i

emptyHtState :: HtState
emptyHtState = HtState (SlotNo 0) Map.empty IntMap.empty

-- | Configuration that cannot be represented safely by the mutable cache.
data ExnLeiosTxCacheConfig
  = InvalidLeiosPointCount !Int
  | -- | Table shift and worst-case transaction count.
    InvalidLeiosCacheCapacity !Int !Int
  deriving (Eq, Show)

instance Exception ExnLeiosTxCacheConfig

-- | A hash-table-backed handle. @nshift@ sizes the table (@2 ^ nshift@ buckets;
-- the node uses 22, 'Ouroboros.Consensus.Leios.TxCache.API.defaultLeiosTxCacheShift') and
-- @k0@\/@k1@ are the SipHash salt (feed a securely-random pair).
newHashTableLeiosTxCache ::
  forall m.
  IOLike m =>
  Int ->
  Word64 ->
  Word64 ->
  m (LeiosTxCache m () VersionWord16)
newHashTableLeiosTxCache nshift k0 k1 = case checkIfIO (Proxy :: Proxy m) of
  Nothing -> newHashTableLeiosTxCacheGeneric nshift k0 k1
  Just Refl ->
    -- The explicit IO argument lets the SPECIALIZE pragmas fire.
    newHashTableLeiosTxCacheGeneric @IO nshift k0 k1

-- | Deliberately retain the generic implementation for benchmarks. Calling this
-- at IO still captures the IOLike dictionary in the handle's operations.
-- Production callers should use 'newHashTableLeiosTxCache'.
newHashTableLeiosTxCacheSlowForBenchmark ::
  IOLike m =>
  Int -> Word64 -> Word64 -> m (LeiosTxCache m () VersionWord16)
{-# OPAQUE newHashTableLeiosTxCacheSlowForBenchmark #-}
newHashTableLeiosTxCacheSlowForBenchmark = newHashTableLeiosTxCacheGeneric

newHashTableLeiosTxCacheGeneric ::
  IOLike m =>
  Int -> Word64 -> Word64 -> m (LeiosTxCache m () VersionWord16)
{-# SPECIALIZE newHashTableLeiosTxCacheGeneric ::
  Int -> Word64 -> Word64 -> IO (LeiosTxCache IO () VersionWord16)
  #-}
newHashTableLeiosTxCacheGeneric nshift k0 k1 = do
  when (maxLeiosPointCount <= 0 || maxLeiosPointCount > 128) $
    throwIO (InvalidLeiosPointCount maxLeiosPointCount)
  ht <- HT.new nshift k0 k1
  stateVar <- MVar.uncheckedNewMVar emptyHtState
  pure
    LeiosTxCache
      { evictOlderThan = \boundary ->
          modifyState stateVar $ \st -> do
            let pruned = max (hsPrunedSlot st) boundary
                (old, _kept) = Map.spanAntitone ((< pruned) . pointSlotNo) (hsPoints st)
                !evPoints = Map.keysSet old
            st' <-
              foldM
                (\s (point, rp) -> releasePoint ht s point rp)
                st{hsPrunedSlot = pruned}
                (Map.toAscList old)
            pure (st', evPoints)
      , insertBody = \point eb ->
          modifyState stateVar $ \st -> insertBodyLocked ht st point (packTxHashes eb)
      , classifyTxs = \point txs ->
          MVar.withMVar stateVar $ \st ->
            if Map.notMember point (hsPoints st)
              then pure $! foldl' (\acc (_txh, size) -> acc <> bucketTxArrival TxEvicted size) mempty txs
              else
                foldM
                  ( \ !acc (txh, size) -> do
                      held <- HT.lookup ht (txHashKey txh)
                      let prior = case held of Nothing -> TxWasAbsent; Just _ -> TxWasHeld
                      pure $! acc <> bucketTxArrival prior size
                  )
                  mempty
                  txs
      , insertLandedTxs = \point landed ->
          modifyState stateVar $ \st -> case Map.lookup point (hsPoints st) of
            Nothing -> do
              let !arrival = foldMap (bucketTxArrival TxEvicted . ltSize) landed
              pure (st, arrival)
            Just (MkRetainedPoint pid _) ->
              (,) st <$> foldM (insertLandedTx ht st point pid) mempty landed
      , withLookupTx = \k ->
          MVar.withMVar stateVar $ \_ -> k (lookupOne ht)
      }

-- | Update the state and the table. See Note [Every update masks asynchronous
-- exceptions].
modifyState ::
  IOLike m => MVar.StrictMVar m HtState -> (HtState -> m (HtState, r)) -> m r
modifyState = MVar.modifyMVarMasked

-- Note [Every update masks asynchronous exceptions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- The table is a mutable array outside the 'MVar': a peer thread killed
-- halfway through an update gets its 'HtState' rolled back, but not the table
-- entries it already wrote, and nothing will ever evict those.
--
-- No test covers this, for 'insertBody' or 'evictOlderThan': neither IOSimPOR
-- nor a real thread killed at a random time lands the exception inside a walk
-- over a body, and a pause point for a test would have to live in this module.

{-------------------------------------------------------------------------------
  Bodies
-------------------------------------------------------------------------------}

-- | What the table retains of a body to evict its point later: each referenced
-- tx's hash, in body order, in one byte string at 32 bytes per tx, about as much
-- as the body's own encoding takes. The table retains up to
-- 'maxLeiosPointCount' (128) of them, of up to
-- 'Ouroboros.Consensus.Leios.Types.maxEndorserBlockBytesSize' (600 kB) each, so
-- about 70 MB at worst; a decoded 'EndorserBlock' would cost several times
-- more.
newtype PackedTxHashes = MkPackedTxHashes SBS.ShortByteString

packTxHashes :: EndorserBlock -> PackedTxHashes
packTxHashes = MkPackedTxHashes . mconcat . map (hashToBytesShort . fst) . endorserBlockReferences

-- | How many txs the body references.
packedTxCount :: PackedTxHashes -> Int
packedTxCount (MkPackedTxHashes hashes) = SBS.length hashes `div` 32

-- | The table's key of the tx the body references at this offset, read without
-- building the tx's hash.
bodyTxKey :: PackedTxHashes -> TxOffset -> HT.Key
bodyTxKey (MkPackedTxHashes hashes) off = keyAt hashes (32 * off)

-- | The 32-byte hash as the table's four-word 'HT.Key' (big-endian words).
txHashKey :: TxHash -> HT.Key
txHashKey txh = case hashToPackedBytes txh of
  PackedBytes32 w0 w1 w2 w3 -> HT.Key w0 w1 w2 w3
  -- A 32-byte hash is always 'PackedBytes32'.
  _ -> keyAt (hashToBytesShort txh) 0

-- | The four big-endian words of the 32 bytes at this byte offset.
keyAt :: SBS.ShortByteString -> Int -> HT.Key
keyAt bytes off = HT.Key (wordAt 0) (wordAt 8) (wordAt 16) (wordAt 24)
 where
  wordAt i =
    foldl
      (\acc j -> acc `unsafeShiftL` 8 .|. fromIntegral (SBS.index bytes (off + i + j)))
      (0 :: Word64)
      [0 .. 7]

{-------------------------------------------------------------------------------
  Points
-------------------------------------------------------------------------------}

-- | 'insertBody', holding the lock. See
-- 'Ouroboros.Consensus.Leios.TxCache.Reference.insertBody'.
insertBodyLocked ::
  PrimMonad m =>
  HT.MutableHashTable (PrimState m) ->
  HtState ->
  LeiosPoint ->
  PackedTxHashes ->
  m (HtState, (Maybe LeiosTxCacheInsertBodySummary, Map TxOffset TxLocation))
{-# SPECIALIZE insertBodyLocked ::
  HT.MutableHashTable (PrimState IO) ->
  HtState ->
  LeiosPoint ->
  PackedTxHashes ->
  IO (HtState, (Maybe LeiosTxCacheInsertBodySummary, Map TxOffset TxLocation))
  #-}
insertBodyLocked ht st point b
  | pointSlotNo point < hsPrunedSlot st = ignore st
  | Map.member point (hsPoints st) = ignore st
  | Map.size (hsPoints st) >= maxLeiosPointCount
  , Just (oldest, _) <- Map.lookupMin (hsPoints st)
  , point < oldest {- hash breaks slot ties -} =
      ignore st
  | otherwise = do
      st1 <- evictOldestIfFull ht st
      -- Small scan of 128 is fine
      case find (`IntMap.notMember` hsPointsById st1) [0 .. maxLeiosPointCount - 1] of
        -- Unreachable: after 'evictOldestIfFull', fewer than
        -- 'maxLeiosPointCount' points hold ids.
        --
        -- The test for parity with @Reference.hs@ should fail if this is
        -- actually reachable.  And eve nif if that test some how didn't fail,
        -- ignoring a body incorrectly here would only lose out on reuse,
        -- without threatening soundless/safety.
        Nothing -> ignore st1
        Just i -> insertNewPoint ht st1 point (MkPointId i) b
 where
  ignore s = (,) s . (,) Nothing <$> locateTxs ht s b

-- | Retain this point as the given 'PointId' with the given body
--
-- PREREQ this point is not already retained
--
-- PREREQ this 'PointId' is free
--
-- Make this point the youngest reference of each tx the table holds, if it is
-- younger, while summarising those txs and collecting their locations.
insertNewPoint ::
  PrimMonad m =>
  HT.MutableHashTable (PrimState m) ->
  HtState ->
  LeiosPoint ->
  PointId ->
  PackedTxHashes ->
  m (HtState, (Maybe LeiosTxCacheInsertBodySummary, Map TxOffset TxLocation))
insertNewPoint ht st point pid b = do
  let n = packedTxCount b
      go !off !aa !vv !located
        | off >= n = pure (aa, vv, located)
        | otherwise = do
            mv <- HT.alter ht (bodyTxKey b off) $ fmap $ \word ->
              if younger st point (youngestOf word)
                then withYoungest pid word
                else word
            case mv of
              Nothing -> go (off + 1) aa vv located
              Just word -> do
                let dv
                      | isValidated word = 1
                      | otherwise = 0
                go
                  (off + 1)
                  (aa + 1)
                  (vv + dv)
                  (maybe located (\l -> Map.insert off l located) (locationOf st word))
  (acquired, validated, located) <- go 0 0 0 Map.empty
  cacheTxCount <- HT.size ht
  let !summary =
        MkLeiosTxCacheInsertBodySummary
          { ibsTxsInEb = n
          , ibsAcquired = acquired
          , ibsValidated = validated
          , ibsCacheTxCount = cacheTxCount
          , ibsCacheCapacity = HT.capacity ht
          }
  pure
    ( st
        { hsPoints = Map.insert point (MkRetainedPoint pid b) (hsPoints st)
        , hsPointsById = IntMap.insert (unPointId pid) point (hsPointsById st)
        }
    , (Just summary, located)
    )

-- | Evict the oldest retained point if 'maxLeiosPointCount' are retained.
evictOldestIfFull ::
  PrimMonad m =>
  HT.MutableHashTable (PrimState m) ->
  HtState ->
  m (HtState)
evictOldestIfFull ht st = case Map.minViewWithKey (hsPoints st) of
  Just ((oldest, rp), _rest)
    | Map.size (hsPoints st) >= maxLeiosPointCount -> releasePoint ht st oldest rp
  _ -> pure st

-- | Evict the oldest retained point, freeing that 'PointId'
--
-- Also visits every tx the body references. If this point is the tx's youngest
-- reference, evicts the tx. Otherwise, if this point is the tx's recorded
-- location, forget's that the tx is located there (because the stored 'PointId'
-- is now free!).
releasePoint ::
  PrimMonad m =>
  HT.MutableHashTable (PrimState m) ->
  HtState ->
  LeiosPoint ->
  RetainedPoint ->
  m (HtState)
{-# SPECIALIZE releasePoint ::
  HT.MutableHashTable (PrimState IO) ->
  HtState ->
  LeiosPoint ->
  RetainedPoint ->
  IO (HtState)
  #-}
releasePoint ht st point (MkRetainedPoint pid b) = do
  forM_ [0 .. packedTxCount b - 1] $ \off ->
    void $ HT.alter ht (bodyTxKey b off) $ \case
      Nothing -> Nothing
      Just word
        | youngestOf word == unPointId pid -> Nothing
        | Just (i, _) <- locOf word
        , unPointId pid == i ->
            Just (withoutLoc word)
        | otherwise -> Just word
  pure
    st
      { hsPoints = Map.delete point (hsPoints st)
      , hsPointsById = IntMap.delete (unPointId pid) (hsPointsById st)
      }

-- | Whether this point is younger than the retained point with this id.
younger :: HtState -> LeiosPoint -> Int -> Bool
younger st point i = maybe True (point >) (IntMap.lookup i (hsPointsById st))

{-------------------------------------------------------------------------------
  Txs
-------------------------------------------------------------------------------}

-- | Record that this 'PointId' now holds this tx, at this offset of its
-- body. See 'Ouroboros.Consensus.Leios.TxCache.Reference.insertLandedTx'.
insertLandedTx ::
  PrimMonad m =>
  HT.MutableHashTable (PrimState m) ->
  HtState ->
  LeiosPoint ->
  PointId ->
  FetchArrivalBytes ->
  LandedTx () VersionWord16 ->
  m FetchArrivalBytes
{-# SPECIALIZE insertLandedTx ::
  HT.MutableHashTable (PrimState IO) ->
  HtState ->
  LeiosPoint ->
  PointId ->
  FetchArrivalBytes ->
  LandedTx () VersionWord16 ->
  IO FetchArrivalBytes
  #-}
insertLandedTx ht st point pid fab (MkLandedTx off txh sz txst) = do
  let key = txHashKey txh
  mv <-
    HT.alter ht key $
      Just . \case
        Nothing -> withLoc pid off (withYoungest pid (tagBits txst))
        Just word ->
          let updTag = case txst of
                TxValidated _ -> withTag txst
                TxInserted () -> id
              updLocation = case locationOf st word of
                Just (MkTxLocation src _) | point < src -> id
                _ -> withLoc pid off
              updYoungest
                | younger st point (youngestOf word) = withYoungest pid
                | otherwise = id
           in updTag . updLocation . updYoungest $ word
  let prior = case mv of
        Nothing -> TxWasAbsent
        Just _ -> TxWasHeld
  pure $! fab <> bucketTxArrival prior sz

lookupOne ::
  PrimMonad m =>
  HT.MutableHashTable (PrimState m) -> TxHash -> m (StrictMaybe (TxState () VersionWord16))
{-# SPECIALIZE lookupOne ::
  HT.MutableHashTable (PrimState IO) -> TxHash -> IO (StrictMaybe (TxState () VersionWord16))
  #-}
lookupOne ht txh =
  HT.lookup ht (txHashKey txh) >>= \case
    Nothing -> pure SNothing
    Just word -> pure $ SJust $ tagOf word

-- | Where each tx this body references landed, by offset, if the table knows.
locateTxs ::
  PrimMonad m =>
  HT.MutableHashTable (PrimState m) ->
  HtState ->
  PackedTxHashes ->
  m (Map TxOffset TxLocation)
{-# SPECIALIZE locateTxs ::
  HT.MutableHashTable (PrimState IO) ->
  HtState ->
  PackedTxHashes ->
  IO (Map TxOffset TxLocation)
  #-}
locateTxs ht st b = go 0 Map.empty
 where
  n = packedTxCount b
  go !off !located
    | off >= n = pure located
    | otherwise = do
        mv <- HT.lookup ht (bodyTxKey b off)
        go (off + 1) (maybe located (\l -> Map.insert off l located) (locationOf st =<< mv))

{-------------------------------------------------------------------------------
  The packed word

  > bit  63 whether located
  > bit  62 whether validated
  > bits 61..55 location's point id, when located
  > bits 54..31 location's offset, when located
  > bits 30..24 youngest reference's point id
  > bits 23..8 validated version, when validated
  > bits 7..0 unused

  The two flags stay adjacent, in the same order as their payloads: location,
  then validation. The youngest reference's point id stays with the location
  fields.

  15 bits cover all offsets the design's limit on EB body size might require. 16
  bits hold all of the 'VersionWord16' (so decoding can't fail) this tx was
  (most recently) validated under.
-------------------------------------------------------------------------------}

tagBits :: TxState () VersionWord16 -> Word64
tagBits = \case
  TxInserted () -> 0
  TxValidated (MkVersionWord16 v) -> bit 62 .|. (fromIntegral v `unsafeShiftL` 8)

-- | Whether bit 62 says the tx was validated.
isValidated :: Word64 -> Bool
isValidated w = testBit w 62

-- | Bit 62 says whether the tx was validated, and bits 23..8 under which major
-- protocol version.
tagOf :: Word64 -> TxState () VersionWord16
tagOf w
  | not (isValidated w) = TxInserted ()
  | otherwise = TxValidated $ MkVersionWord16 $ fromIntegral $ w `unsafeShiftR` 8

-- | Replace both the validation flag and the version.
withTag :: TxState () VersionWord16 -> Word64 -> Word64
withTag tag w = (w .&. complement tagMask) .|. tagBits tag
 where
  tagMask = bit 62 .|. (0xFFFF `unsafeShiftL` 8)

-- | The id of the tx's youngest reference.
youngestOf :: Word64 -> Int
youngestOf w = fromIntegral ((w `unsafeShiftR` 24) .&. 0x7F)

withYoungest :: PointId -> Word64 -> Word64
withYoungest pid w =
  (w .&. complement (0x7F `unsafeShiftL` 24))
    .|. (fromIntegral (unPointId pid) `unsafeShiftL` 24)

-- | The id of the tx's location's point, and its offset there, if it has one.
locOf :: Word64 -> Maybe (Int, TxOffset)
locOf w
  | testBit w 63 =
      Just
        (fromIntegral ((w `unsafeShiftR` 55) .&. 0x7F), fromIntegral ((w `unsafeShiftR` 31) .&. 0xFFFFFF))
  | otherwise = Nothing

withLoc :: PointId -> TxOffset -> Word64 -> Word64
withLoc pid off w =
  withoutLoc w
    .|. bit 63
    .|. (fromIntegral (unPointId pid) `unsafeShiftL` 55)
    .|. ((fromIntegral off .&. 0xFFFFFF) `unsafeShiftL` 31)

-- | Clear the location, preserving the validation state and youngest reference.
withoutLoc :: Word64 -> Word64
withoutLoc w = w .&. complement locationMask
 where
  locationMask = bit 63 .|. (0x7F `unsafeShiftL` 55) .|. (0xFFFFFF `unsafeShiftL` 31)

-- | The tx's location, if it has one.
locationOf :: HtState -> Word64 -> Maybe TxLocation
locationOf st w = do
  (i, off) <- locOf w
  src <- IntMap.lookup i (hsPointsById st)
  Just (MkTxLocation src off)
