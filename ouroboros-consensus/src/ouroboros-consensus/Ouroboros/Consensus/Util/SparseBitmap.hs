{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A sparse bitmap: a non-empty set of absolute indices in @[0, totalWidth)@,
-- stored as a map from chunk index to that chunk's dense
-- 'NEBitmap.NonEmptyBitmap', each chunk covering @chunkWidth@ indices (the
-- last chunk may be narrower, covering whatever remains). Only chunks naming
-- at least one index are stored, so a bitmap over a wide total width still
-- costs one dense chunk per non-empty chunk, not one over the whole width.
--
-- Two independent ways in, one out:
--
-- * 'fromIndices' builds one from a set of absolute indices, or
-- * 'decodeCbor' \/ 'encodeCbor' round-trips one through the wire's CBOR map
--   of chunk index to chunk bytes.
--
-- Both construction paths can fail: 'fromIndices' via 'SparseBitmapError' (a
-- bad chunk or total width, or an index outside it), and 'decodeCbor' on the
-- same grounds plus 'SizedNEIntMapError' for the generic non-empty-map shape
-- (too many entries, none at all, or keys out of order).
--
-- 'propSparseBitmap' checks the invariants every 'SparseBitmap' must uphold:
-- round-tripping through 'fromIndices' \/ 'toIndices' and through
-- 'encodeCbor' \/ 'decodeCbor', and that 'popCount' agrees with the number of
-- set indices.
--
-- Intended for qualified import:
--
-- > import qualified Ouroboros.Consensus.Util.SparseBitmap as SparseBitmap
module Ouroboros.Consensus.Util.SparseBitmap
  ( SparseBitmap
  , SparseBitmapError (..)
  , SizedNEIntMapError (..)
  , fromIndices
  , toIndices
  , popCount
  , pretty
  , encodeCbor
  , decodeCbor
  , propSparseBitmap
  ) where

import qualified Codec.CBOR.ByteArray as CBOR.BA
import qualified Codec.CBOR.ByteArray.Sliced as Sliced
import qualified Codec.CBOR.Decoding as CBOR
import qualified Codec.CBOR.Encoding as CBOR
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Write as CBOR
import Control.DeepSeq (NFData (rnf))
import Control.Exception (Exception)
import Control.Monad (foldM, unless, when)
import Control.Monad.Except (Except, runExcept, throwError)
import qualified Data.ByteString.Lazy as BSL
import Data.IntMap.NonEmpty (NEIntMap)
import qualified Data.IntMap.NonEmpty as NEIntMap
import Data.IntSet.NonEmpty (NEIntSet)
import qualified Data.IntSet.NonEmpty as NEIntSet
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NEList
import Data.Primitive.ByteArray (foldrByteArray)
import Data.Word (Word16, Word8)
import qualified Numeric
import qualified Ouroboros.Consensus.Util.NonEmptyBitmap as NEBitmap

-- * API

-- | A sparse bitmap over indices in @[0, 'sbTotalWidth')@. Chunks are keyed by
-- their zero-based index and are non-zero. Every chunk except the last has
-- width 'sbChunkWidth', the last chunk has the remaining width.
data SparseBitmap = SparseBitmap
  { sbMap :: NEIntMap NEBitmap.NonEmptyBitmap
  , sbChunkWidth :: Int
  , sbTotalWidth :: Int
  }
  deriving stock (Show, Eq)

instance NFData SparseBitmap where
  rnf SparseBitmap{..} = rnf sbMap `seq` rnf sbChunkWidth `seq` rnf sbTotalWidth

-- | Why 'fromIndices' or 'decodeCbor' rejected their arguments. The
-- @Internal@-prefixed constructor signals a bug in 'SparseBitmap' itself: it
-- is not reachable by any caller's input.
data SparseBitmapError
  = -- | the invalid chunk width
    NonPositiveChunkWidth !Int
  | -- | the invalid total width
    NonPositiveTotalWidth !Int
  | -- | the negative index
    NegativeIndex !Int
  | -- | the index, and the total width it is not below
    IndexNotBelowTotalWidth !Int !Int
  | -- | the negative chunk index
    NegativeChunkIndex !Int
  | -- | the chunk index, and the last valid chunk index it exceeds
    ChunkIndexTooLarge !Int !Int
  | -- | the chunk width an index within a chunk is not below: impossible,
    -- since 'chunkPart' derives it via @divMod chunkWidth@
    InternalIndexNotBelowChunkWidth !Int
  deriving (Eq, Show)

instance Exception SparseBitmapError

-- | @fromIndices width totalWidth indices@ constructs a sparse bitmap @totalWidth@ long from absolute bit indices.
--
-- Fails if 'width' or 'totalWidth' is non-positive or an index in @indices@ is outside @[0, totalWidth)@.
fromIndices :: Int -> Int -> NEIntSet -> Except SparseBitmapError SparseBitmap
fromIndices chunkWidth _ _ | chunkWidth <= 0 = throwError (NonPositiveChunkWidth chunkWidth)
fromIndices _ totalWidth _ | totalWidth <= 0 = throwError (NonPositiveTotalWidth totalWidth)
fromIndices chunkWidth totalWidth indices = do
  let (first NEList.:| rest) = NEIntSet.toAscList indices
  (firstChunkIndex, firstIndexInChunk) <- chunkPart first

  indicesByChunk <-
    foldM
      ( \chunks index -> do
          (chunkIndex, indexInChunk) <- chunkPart index
          return $ NEIntMap.insertWith (<>) chunkIndex (NEIntSet.singleton indexInChunk) chunks
      )
      (NEIntMap.singleton firstChunkIndex (NEIntSet.singleton firstIndexInChunk))
      rest

  chunks <-
    NEIntMap.traverseWithKey (\chunkIndex -> mkBitmap (chunkWidthFor' chunkIndex)) indicesByChunk

  pure $ SparseBitmap chunks chunkWidth totalWidth
 where
  mkBitmap :: Int -> NEIntSet -> Except SparseBitmapError NEBitmap.NonEmptyBitmap
  mkBitmap width idxs =
    case NEBitmap.fromIndices width (fmap fromIntegral (NEIntSet.toAscList idxs) :: NonEmpty Word16) of
      Nothing -> throwError (InternalIndexNotBelowChunkWidth width)
      Just bitmap -> pure bitmap

  chunkPart :: Int -> Except SparseBitmapError (Int, Int)
  chunkPart index
    | index < 0 = throwError (NegativeIndex index)
    | index >= totalWidth = throwError (IndexNotBelowTotalWidth index totalWidth)
  chunkPart index =
    let (chunkIndex, indexInChunk) = index `divMod` chunkWidth
     in pure (chunkIndex, indexInChunk)

  chunkWidthFor' = chunkWidthFor chunkWidth totalWidth

-- | The absolute indices whose bits are set.
toIndices :: SparseBitmap -> NEIntSet
toIndices SparseBitmap{..} =
  NEIntSet.unions $
    fmap indicesInChunk (NEIntMap.toAscList sbMap)
 where
  indicesInChunk (chunkIndex, bitmap) =
    NEIntSet.map (sbChunkWidth * chunkIndex +) (NEBitmap.toIndices bitmap)

-- | The total number of set bits across all chunks.
popCount :: SparseBitmap -> Int
popCount = sum . fmap NEBitmap.numSetBits . NEList.toList . NEIntMap.elems . sbMap

-- | One @index:0x...@ entry per chunk, in ascending chunk-index order.
pretty :: SparseBitmap -> [String]
pretty SparseBitmap{..} =
  fmap showChunk (NEList.toList (NEIntMap.toAscList sbMap))
 where
  showChunk (chunkIndex, bitmap) =
    show chunkIndex
      <> ":0x"
      <> concatMap hex2 (foldrByteArray (:) [] (NEBitmap.bitmapRawByteArray bitmap))

  hex2 :: Word8 -> String
  hex2 word =
    let hex = Numeric.showHex word ""
     in replicate (2 - length hex) '0' <> hex

-- * CBOR

-- | @encodeCbor encodeIndex sparseBitmap@ encodes @sparseBitmap@ as an
-- indefinite-length CBOR map. @encodeIndex@ chooses the wire representation
-- of chunk indices.
encodeCbor :: (Int -> CBOR.Encoding) -> SparseBitmap -> CBOR.Encoding
encodeCbor encodeIndex SparseBitmap{..} =
  encodeSizedNEIntMap encodeIndex encodeBitmap sbMap
 where
  encodeBitmap = CBOR.encodeByteArray . Sliced.fromByteArray . NEBitmap.bitmapRawByteArray

-- | @decodeCbor chunkWidth totalWidth decodeIndex@ decodes a sparse bitmap
-- from either a definite- or indefinite-length CBOR map. @decodeIndex@
-- chooses the wire representation of chunk indices.
--
-- Entries must be strictly ascending, non-zero, and within the bitmap's
-- total width. The final chunk is checked at its remaining width, including
-- that its padding bits are clear.
decodeCbor :: Int -> Int -> CBOR.Decoder s Int -> CBOR.Decoder s SparseBitmap
decodeCbor chunkWidth totalWidth decodeIndex
  | chunkWidth <= 0 = fail . show $ NonPositiveChunkWidth chunkWidth
  | totalWidth <= 0 = fail . show $ NonPositiveTotalWidth totalWidth
  | otherwise = do
      chunks <-
        decodeSizedNEIntMap
          maxChunks
          decodeChunkIndex
          decodeBitmap
      pure SparseBitmap{sbMap = chunks, sbChunkWidth = chunkWidth, sbTotalWidth = totalWidth}
 where
  lastChunkIndex' = lastChunkIndex chunkWidth totalWidth
  maxChunks = lastChunkIndex' + 1

  decodeChunkIndex = do
    chunkIndex <- decodeIndex
    when (chunkIndex < 0) $
      fail . show $
        NegativeChunkIndex chunkIndex
    when (chunkIndex > lastChunkIndex') $
      fail . show $
        ChunkIndexTooLarge chunkIndex lastChunkIndex'
    pure chunkIndex

  decodeBitmap chunkIndex = do
    bitmapBytes <- CBOR.decodeByteArray
    NEBitmap.mkNonEmptyBitmap (chunkWidthFor' chunkIndex) (CBOR.BA.unBA bitmapBytes)

  chunkWidthFor' = chunkWidthFor chunkWidth totalWidth

-- | @encodeSizedNEIntMap encodeKey encodeValue entries@ encodes @entries@
-- as an indefinite-length CBOR map. @encodeKey@ and @encodeValue@ choose the
-- wire representations of keys and values.
encodeSizedNEIntMap ::
  (Int -> CBOR.Encoding) ->
  (a -> CBOR.Encoding) ->
  NEIntMap a ->
  CBOR.Encoding
encodeSizedNEIntMap encodeKey encodeValue =
  (CBOR.encodeMapLenIndef <>)
    . NEIntMap.foldrWithKey
      (\key value rest -> encodeKey key <> encodeValue value <> rest)
      CBOR.encodeBreak

-- | Why 'decodeSizedNEIntMap' rejected its arguments or the CBOR it decoded.
data SizedNEIntMapError
  = -- | the non-positive maximum entry count
    NonPositiveMaxEntries !Int
  | -- | the maximum entry count the map exceeds
    TooManyEntries !Int
  | NoEntries
  | KeysNotStrictlyAscending
  deriving (Eq, Show)

instance Exception SizedNEIntMapError

-- | @decodeSizedNEIntMap maxEntries decodeKey decodeValue@
-- decodes a non-empty CBOR map containing at most @maxEntries@ entries. Both
-- definite- and indefinite-length maps are accepted.
--
-- Map keys must be strictly ascending. @decodeKey@ performs any
-- caller-specific key validation before @decodeValue@ decodes and validates
-- the associated value.
decodeSizedNEIntMap ::
  Int ->
  CBOR.Decoder s Int ->
  (Int -> CBOR.Decoder s a) ->
  CBOR.Decoder s (NEIntMap a)
decodeSizedNEIntMap maxEntries decodeKey decodeValue
  | maxEntries <= 0 = fail . show $ NonPositiveMaxEntries maxEntries
  | otherwise =
      CBOR.decodeMapLenOrIndef >>= \case
        Just entryCount -> decodeDefinite entryCount
        Nothing -> decodeIndefinite
 where
  decodeDefinite entryCount | entryCount > maxEntries = fail . show $ TooManyEntries maxEntries
  decodeDefinite entryCount | entryCount == 0 = fail . show $ NoEntries
  decodeDefinite entryCount = do
    (firstKey, firstValue) <- decodeEntry
    go (entryCount - 1) firstKey (NEIntMap.singleton firstKey firstValue)
   where
    go 0 _previousKey acc = pure acc
    go remainingEntries previousKey acc = do
      (key, value) <- decodeIncreasingEntry previousKey
      go (remainingEntries - 1) key (NEIntMap.insert key value acc)

  decodeIndefinite =
    CBOR.decodeBreakOr >>= \case
      True -> fail . show $ NoEntries
      False -> do
        (firstKey, firstValue) <- decodeEntry
        go 1 firstKey (NEIntMap.singleton firstKey firstValue)
   where
    go entriesRead previousKey acc =
      CBOR.decodeBreakOr >>= \case
        True -> pure acc
        False
          | entriesRead >= maxEntries -> fail . show $ TooManyEntries maxEntries
          | otherwise -> do
              (key, value) <- decodeIncreasingEntry previousKey
              go (entriesRead + 1) key (NEIntMap.insert key value acc)

  decodeIncreasingEntry previousKey = do
    key <- decodeKey
    when (key <= previousKey) $
      fail . show $
        KeysNotStrictlyAscending
    value <- decodeValue key
    pure (key, value)

  decodeEntry = do
    key <- decodeKey
    value <- decodeValue key
    pure (key, value)

-- * Properties

-- | 'SparseBitmap' invariants.
propSparseBitmap :: SparseBitmap -> Except String ()
propSparseBitmap sparseBitmap@SparseBitmap{..} = do
  unless (sbChunkWidth > 0) $
    throwError "SparseBitmap: chunk width must be positive"

  unless (sbTotalWidth > 0) $
    throwError "SparseBitmap: total width must be positive"

  mapM_ checkChunk (NEIntMap.toAscList sbMap)

  unless (all (< sbTotalWidth) (NEIntSet.toAscList (toIndices sparseBitmap))) $
    throwError "SparseBitmap: all indices must be below the total width"

  unless
    (runExcept (fromIndices sbChunkWidth sbTotalWidth (toIndices sparseBitmap)) == Right sparseBitmap)
    $ throwError "SparseBitmap: fromIndices . toIndices must be id"

  case CBOR.deserialiseFromBytes
    (decodeCbor sbChunkWidth sbTotalWidth CBOR.decodeInt)
    (CBOR.toLazyByteString $ encodeCbor CBOR.encodeInt sparseBitmap) of
    Right (rest, decodedSparseBitmap) -> do
      unless (BSL.null rest) $ throwError "SparseBitmap: decodeCbor must consume the entire input"
      unless (decodedSparseBitmap == sparseBitmap) $
        throwError
          ("SparseBitmap: decodeCbor . encodeCbor must be id, but got " <> show decodedSparseBitmap)
    Left err -> throwError ("SparseBitmap: decodeCbor . encodeCbor must be id, but got " <> show err)

  unless (NEIntSet.size (toIndices sparseBitmap) == popCount sparseBitmap) $
    throwError "SparseBitmap: popCount must equal the number of set indices"
 where
  checkChunk :: (Int, NEBitmap.NonEmptyBitmap) -> Except String ()
  checkChunk (chunkIndex, _bitmap)
    | chunkIndex < 0 =
        throwError $
          "SparseBitmap: chunk index " <> show chunkIndex <> " must be non-negative"
    | chunkIndex > lastChunkIndex sbChunkWidth sbTotalWidth =
        throwError $
          "SparseBitmap: chunk index " <> show chunkIndex <> " must be below the total width"
    | otherwise = pure ()

-- * Utilities

-- | The width of a valid chunk. The last chunk may be shorter than the other
-- chunks, because it ends at the final valid absolute index.
--
-- Preconditions: both widths are positive and @chunkIndex@ is in
-- @[0, lastChunkIndex chunkWidth totalWidth]@.
chunkWidthFor :: Int -> Int -> Int -> Int
chunkWidthFor chunkWidth totalWidth chunkIndex
  | chunkIndex < lastChunkIndex chunkWidth totalWidth = chunkWidth
  | otherwise = totalWidth - chunkIndex * chunkWidth

-- | The final valid absolute index is @totalWidth - 1@. Its quotient is the
-- last valid chunk index.
--
-- * chunk width 64, total width 128 → last chunk index 1
-- * chunk width 64, total width 130 → last chunk index 2
lastChunkIndex :: Int -> Int -> Int
lastChunkIndex chunkWidth totalWidth = (totalWidth - 1) `div` chunkWidth
