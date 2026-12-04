{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests of LeiosFetch's codec, the bounds and CBOR encodings it accepts, and
-- of decoding the endorser blocks it carries.
module Test.Consensus.Leios.LeiosFetch.Codec (tests) where

import Cardano.Binary (ToCBOR (..))
import Cardano.Crypto.Hash (Hash (UnsafeHash), castHash, hashToBytes, hashWith)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Hashes (HASH)
import qualified Codec.CBOR.Encoding as CBOR
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Write as CBOR
import Control.Monad.Except (runExcept)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as BS
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Short as SBS
import Data.Containers.ListUtils (nubOrd)
import Data.Functor ((<&>))
import qualified Data.IntSet.NonEmpty as NEIntSet
import Data.List (inits, sort, tails)
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Strict as V
import Data.Word (Word16, Word32, Word64, Word8)
import Network.TypedProtocol.Codec
  ( ActiveState
  , Codec
  , CodecF (..)
  , SomeMessage (..)
  , StateToken
  , runDecoder
  )
import Ouroboros.Consensus.Block (SlotNo (..))
import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , EndorserBlock
  , EndorserBlockHash
  , LeiosPoint (..)
  , LeiosTx (..)
  , Serialised (..)
  , TxHash
  , decodeLeiosPoint
  , decodeLeiosTx
  , decodeSerialisedEndorserBlock
  , deserialiseEndorserBlock
  , encodeEndorserBlock
  , encodeEndorserBlockSize
  , encodeLeiosPoint
  , encodeLeiosTx
  , encodeSerialisedEndorserBlock
  , endorserBlockHash
  , endorserBlockReferences
  , hashSerialisedEndorserBlock
  , maxEndorserBlockBytesSize
  , mkEndorserBlock
  , serialiseEndorserBlock
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type
import Ouroboros.Network.Protocol.Limits (ProtocolSizeLimits (..))
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
  ( Gen
  , Property
  , arbitrary
  , choose
  , conjoin
  , counterexample
  , elements
  , forAllShrink
  , listOf
  , listOf1
  , oneof
  , shrink
  , shrinkList
  , testProperty
  , vectorOf
  , (===)
  )
import Test.Util.Serialisation.CBOR (definite, definiteMap, indefinite, indefiniteMap)

tests :: TestTree
tests =
  testGroup
    "codec"
    [ testGroup
        "the codec accepts either CBOR encoding of a list or map"
        [ testCase "definite message, indefinite txs" $
            decodeMsgLeiosBlockTxsViaLeiosFetchCodec (definite [txsKey, indefinite twoTxs])
              >>= (@?= Just [txA, txB])
        , testCase "indefinite message, definite txs" $
            decodeMsgLeiosBlockTxsViaLeiosFetchCodec (indefinite [txsKey, definite twoTxs])
              >>= (@?= Just [txA, txB])
        , testCase "indefinite message, indefinite txs" $
            decodeMsgLeiosBlockTxsViaLeiosFetchCodec (indefinite [txsKey, indefinite twoTxs])
              >>= (@?= Just [txA, txB])
        , testCase "rejects indefinite txs past the bound" $
            decodeMsgLeiosBlockTxsViaLeiosFetchCodec
              (definite [txsKey, indefinite (twoTxs <> [encodeLeiosTx txA])])
              >>= (@?= Nothing)
        , testCase "rejects a definite empty tx list" $
            decodeMsgLeiosBlockTxsViaLeiosFetchCodec (definite [txsKey, definite []])
              >>= (@?= Nothing)
        , testCase "rejects an indefinite empty tx list" $
            decodeMsgLeiosBlockTxsViaLeiosFetchCodec (definite [txsKey, indefinite []])
              >>= (@?= Nothing)
        , testCase "rejects an indefinite message with an extra field" $
            decodeMsgLeiosBlockTxsViaLeiosFetchCodec (indefinite [txsKey, definite twoTxs, CBOR.encodeWord 0])
              >>= (@?= Nothing)
        , testCase "an indefinite point" $
            decodeMsgLeiosBlockRequestViaLeiosFetchCodec (definite [CBOR.encodeWord 1, snd onePoint])
              >>= (@?= Just (fst onePoint))
        , testCase "an endorser block CBOR-in-CBOR" $
            decodeMsgLeiosBlockViaLeiosFetchCodec (definite [CBOR.encodeWord 2, cborInCbor (snd oneRefEb)])
              >>= (@?= Just (serialised (snd oneRefEb)))
        , testCase "a definite chunk map" $
            decodeMsgLeiosBlockTxsRequestViaLeiosFetchCodec
              (definite [txsRequestKey, somePoint, definiteMap [chunk0]])
              >>= (@?= Just (fst onePoint, oneTxsBitmap))
        , testCase "an indefinite chunk map" $
            decodeMsgLeiosBlockTxsRequestViaLeiosFetchCodec
              (definite [txsRequestKey, somePoint, indefiniteMap [chunk0]])
              >>= (@?= Just (fst onePoint, oneTxsBitmap))
        , testCase "rejects a chunk index past the bound" $
            decodeMsgLeiosBlockTxsRequestViaLeiosFetchCodec
              (definite [txsRequestKey, somePoint, indefiniteMap [chunk0, chunkPastBound]])
              >>= (@?= Nothing)
        ]
    , testGroup
        "the codec refuses a hash that is not 32 bytes"
        [ testCase "an endorser block hash of 31 bytes" $
            decodeMsgLeiosBlockRequestViaLeiosFetchCodec (definite [CBOR.encodeWord 1, pointOf 31])
              >>= (@?= Nothing)
        , testCase "an endorser block hash of 33 bytes" $
            decodeMsgLeiosBlockRequestViaLeiosFetchCodec (definite [CBOR.encodeWord 1, pointOf 33])
              >>= (@?= Nothing)
        ]
    , testGroup
        "the codec carries an endorser block's bytes without decoding them"
        [ testCase "even bytes that are no endorser block" $
            decodeMsgLeiosBlockViaLeiosFetchCodec (definite [CBOR.encodeWord 2, cborInCbor garbage])
              >>= (@?= Just (serialised garbage))
        , testCase "rejects an endorser block that is not CBOR-in-CBOR" $
            decodeMsgLeiosBlockViaLeiosFetchCodec (definite [CBOR.encodeWord 2, snd oneRefEb])
              >>= (@?= Nothing)
        ]
    , testGroup
        "the byte limit admits a MsgLeiosBlock of the largest endorser block"
        [ testCase "a definite message" $ fitsByteLimit definite
        , testCase "an indefinite message" $ fitsByteLimit indefinite
        ]
    , testCase "the codec rejects an endorser block larger than maxEndorserBlockBytesSize" $ do
        let eb = encodeEndorserBlock (endorserBlockOfSize (maxSize + 1))
            msg = definite [CBOR.encodeWord 2, cborInCbor eb]
        BS.length (CBOR.toStrictByteString eb) @?= maxSize + 1
        -- Its message fits the byte limit, so only the codec can reject it.
        assertFitsByteLimit msg
        decodeMsgLeiosBlockViaLeiosFetchCodec msg >>= (@?= Nothing)
    , testCase "the codec writes an endorser block's bytes as they are, CBOR-in-CBOR" $
        CBOR.toStrictByteString (encodeSerialisedEndorserBlock (serialiseEndorserBlock (fst oneRefEb)))
          @?= CBOR.toStrictByteString (cborInCbor (snd oneRefEb))
    , testGroup
        "deserialiseEndorserBlock"
        [ testProperty
            "keeps, sizes and hashes exactly the bytes it decodes"
            prop_deserialisesEndorserBlockBytes
        , testCase "a definite map" $
            deserialiseVia (snd oneRefEb) @?= Just (fst oneRefEb)
        , testCase "keeps the bytes of an indefinite map" $ do
            let eb = indefiniteMap [reference (BS.replicate 32 7)]
                decoded = deserialiseVia eb
            fmap (CBOR.toStrictByteString . encodeEndorserBlock) decoded
              @?= Just (CBOR.toStrictByteString eb)
            -- The same reference as 'oneRefEb', but other bytes.
            assertBool "hashes the bytes received" $
              fmap endorserBlockHash decoded /= Just (endorserBlockHash (fst oneRefEb))
        , testCase "rejects an empty endorser block" $
            deserialiseVia (definiteMap []) @?= Nothing
        , testCase "rejects an endorser block naming a transaction twice" $
            deserialiseVia (definiteMap (replicate 2 (reference (BS.replicate 32 7)))) @?= Nothing
        , testCase "rejects a tx hash of 31 bytes" $
            deserialiseVia (ebReferencing 31) @?= Nothing
        , testCase "rejects a tx hash of 33 bytes" $
            deserialiseVia (ebReferencing 33) @?= Nothing
        , testCase "rejects an endorser block larger than maxEndorserBlockBytesSize" $
            deserialiseVia (encodeEndorserBlock (endorserBlockOfSize (maxSize + 1))) @?= Nothing
        , testCase "accepts one of maxEndorserBlockBytesSize" $
            assertBool "rejects it" $
              isJust (deserialiseVia (encodeEndorserBlock (endorserBlockOfSize maxSize)))
        ]
    ]

-- | The bytes of this encoding, CBOR-in-CBOR.
cborInCbor :: CBOR.Encoding -> CBOR.Encoding
cborInCbor enc = CBOR.encodeTag 24 <> CBOR.encodeBytes (CBOR.toStrictByteString enc)

-- | The bytes of this encoding, as the codec carries them.
serialised :: CBOR.Encoding -> Serialised EndorserBlock
serialised = Serialised . CBOR.toLazyByteString

-- | Bytes that are no CBOR.
garbage :: CBOR.Encoding
garbage = CBOR.encodePreEncoded (BS.pack [0xff, 0x00, 0x1f])

-- | Decode the endorser block of these bytes, as of Dijkstra.
deserialiseVia :: CBOR.Encoding -> Maybe EndorserBlock
deserialiseVia = either (const Nothing) Just . deserialiseEndorserBlock (Proxy @DijkstraEra) . serialised

-- | The codec accepts a 'MsgLeiosBlock' of an endorser block of
-- 'maxEndorserBlockBytesSize' in this list encoding, and the message fits
-- 'byteLimitsLeiosFetch'.
fitsByteLimit :: ([CBOR.Encoding] -> CBOR.Encoding) -> Assertion
fitsByteLimit list = do
  BS.length (CBOR.toStrictByteString eb) @?= maxSize
  decoded <- decodeMsgLeiosBlockViaLeiosFetchCodec msg
  assertBool "the codec rejects the message" (isJust decoded)
  assertFitsByteLimit msg
 where
  eb = encodeEndorserBlock (endorserBlockOfSize maxSize)
  msg = list [CBOR.encodeWord 2, cborInCbor eb]

assertFitsByteLimit :: CBOR.Encoding -> Assertion
assertFitsByteLimit msg =
  assertBool
    (show size <> " bytes exceed the limit of " <> show msgLeiosBlockByteLimit)
    (size <= msgLeiosBlockByteLimit)
 where
  size = fromIntegral (BSL.length (CBOR.toLazyByteString msg))

msgLeiosBlockByteLimit :: Word
msgLeiosBlockByteLimit = sizeLimitForState (byteLimitsLeiosFetch (fromIntegral . BSL.length)) SingBlock

maxSize :: Int
maxSize = fromIntegral maxEndorserBlockBytesSize

-- | An endorser block whose encoding takes this many bytes, for sizes near
-- 'maxSize': after a 3-byte map header, each reference takes 35 bytes, or 36
-- for a size of 100.
endorserBlockOfSize :: Int -> EndorserBlock
endorserBlockOfSize size =
  mkEndorserBlock [(distinctTxHash i, if i < spare then 100 else 1) | i <- [0 .. n - 1]]
 where
  (n, spare) = (size - 3) `divMod` 35

-- | A tx hash for each 'Int' from 0 to @2^32 - 1@.
distinctTxHash :: Int -> TxHash
distinctTxHash i = UnsafeHash $ SBS.pack $ replicate 28 0 <> [fromIntegral (i `shiftR` s) | s <- [24, 16, 8, 0]]

-- | 'deserialiseEndorserBlock' keeps exactly the bytes it decodes, no matter
-- how the @{ + (bytes .size 32) => (uint .size 4) }@ is encoded: the decoded
-- endorser block names those references, and keeps, sizes and hashes exactly
-- those bytes, as 'hashSerialisedEndorserBlock' hashes them undecoded.
--
-- The encodings vary whether the map is definite or indefinite, whether each
-- hash is definite or in chunks, and the width of every head.
--
-- TODO Maybe upstream some of this test and/or reuse some upstream components.
-- It's good to be self-contained, focused, and exhaustive, but that's in
-- tension with reusing the relevant tools.
prop_deserialisesEndorserBlockBytes :: Property
prop_deserialisesEndorserBlockBytes =
  forAllShrink genEbBytesRecipe shrinkEbBytesRecipe $ \recipe ->
    let bytes = ebRecipeBytes recipe
     in case deserialiseVia (CBOR.encodePreEncoded bytes) of
          Nothing -> counterexample "the endorser block does not decode" False
          Just eb ->
            conjoin
              [ counterexample "references" $ endorserBlockReferences eb === ebRecipeReferences recipe
              , counterexample "bytes" $ CBOR.toStrictByteString (encodeEndorserBlock eb) === bytes
              , counterexample "size" $ encodeEndorserBlockSize eb === fromIntegral (BS.length bytes)
              , counterexample "hash" $ endorserBlockHash eb === castHash (hashWith @HASH id bytes)
              , counterexample "undecoded hash" $
                  hashSerialisedEndorserBlock (Serialised (BSL.fromStrict bytes)) === endorserBlockHash eb
              ]

-- | An encoding of an endorser block's references.
data EbBytesRecipe = EbBytesRecipe Framing [RefRecipe]
  deriving Show

-- | A list or map: definite, its head of at least this width, or indefinite.
data Framing = Definite ArgBytes | Indefinite
  deriving Show

-- | A reference: its tx hash with the framing of that byte string, and its tx
-- size with the width of that head.
data RefRecipe = RefRecipe (TxHash, BytesFraming) (BytesSize, ArgBytes)
  deriving Show

-- | A byte string: definite, its head of at least this width, or indefinite,
-- in chunks of these lengths, each with its head of at least this width.
--
-- TODO Dijkstra's decoders accept indefinite-length byte strings, but that
-- support will be revoked before Dijkstra ships. This test will then fail on
-- 'Chunks', and we deliberately leave it to whoever integrates that ledger
-- change to remove 'Chunks' and its branches from this recipe.
data BytesFraming = DefiniteBytes ArgBytes | Chunks [(Word16, ArgBytes)]
  deriving Show

-- | The fewest bytes a CBOR head spends on its argument after its first byte.
-- It spends more if the argument needs them.
data ArgBytes = Arg0 | Arg1 | Arg2 | Arg4 | Arg8
  deriving (Show, Eq, Ord, Enum, Bounded)

genEbBytesRecipe :: Gen EbBytesRecipe
genEbBytesRecipe = do
  hashes <- nubOrd <$> listOf1 (vectorOf 32 arbitrary)
  EbBytesRecipe <$> genFraming <*> traverse genRef hashes
 where
  genRef hash =
    RefRecipe
      <$> ((,) (UnsafeHash (SBS.pack hash)) <$> genBytesFraming)
      <*> ((,) <$> genTxSize <*> genArgBytes)

  genTxSize :: Gen Word32
  genTxSize = oneof [choose (0, 23), choose (24, 255), choose (256, 65535), arbitrary]

  genFraming = oneof [Definite <$> genArgBytes, pure Indefinite]

  genBytesFraming = oneof [DefiniteBytes <$> genArgBytes, Chunks <$> genChunks]

  -- The 32 bytes of a hash, cut at some points along them. Cuts may coincide
  -- or fall at either end, leaving empty chunks.
  genChunks = do
    cuts <- sort <$> listOf (choose (0, 32))
    traverse (\len -> (,) len <$> genArgBytes) $ zipWith (-) (cuts <> [32]) (0 : cuts)

  genArgBytes = elements [minBound .. maxBound]

-- | Drop references, but keep one, since the decoder rejects an empty map;
-- shrink each tx size; narrow each head; make the map or a hash definite; and
-- join adjacent chunks. The hashes stay as they are, so they stay distinct.
shrinkEbBytesRecipe :: EbBytesRecipe -> [EbBytesRecipe]
shrinkEbBytesRecipe (EbBytesRecipe ebFraming refs) =
  [EbBytesRecipe ebFraming' refs | ebFraming' <- shrinkFraming ebFraming]
    <> [EbBytesRecipe ebFraming refs' | refs' <- shrinkList shrinkRef refs, not (null refs')]
 where
  shrinkRef (RefRecipe (hash, hashFraming) (size, sizeWidth)) =
    [RefRecipe (hash, hashFraming') (size, sizeWidth) | hashFraming' <- shrinkBytesFraming hashFraming]
      <> [RefRecipe (hash, hashFraming) (size', sizeWidth) | size' <- shrink size]
      <> [RefRecipe (hash, hashFraming) (size, sizeWidth') | sizeWidth' <- shrinkArgBytes sizeWidth]

  shrinkFraming = \case
    Indefinite -> [Definite minBound]
    Definite w -> Definite <$> shrinkArgBytes w

  -- A definite byte string can only narrow its head. Chunks can become the
  -- definite byte string with the narrowest head, join two neighbours into one
  -- chunk with the narrower of their heads, or narrow one chunk's head.
  shrinkBytesFraming = \case
    DefiniteBytes w -> DefiniteBytes <$> shrinkArgBytes w
    Chunks chunks ->
      DefiniteBytes minBound
        : [ Chunks (pre <> [(len1 + len2, min w1 w2)] <> post)
          | (pre, (len1, w1) : (len2, w2) : post) <- splits chunks
          ]
          <> [ Chunks (pre <> [(len, w')] <> post)
             | (pre, (len, w) : post) <- splits chunks
             , w' <- shrinkArgBytes w
             ]

  -- Every way to cut the list in two.
  splits xs = zip (inits xs) (tails xs)

  shrinkArgBytes w = takeWhile (< w) [minBound .. w]

ebRecipeBytes :: EbBytesRecipe -> BS.ByteString
ebRecipeBytes (EbBytesRecipe framing refs) =
  framedBytes 5 framing (length refs) $ foldMap refBytes refs
 where
  refBytes (RefRecipe (hash, hashFraming) (size, sizeWidth)) =
    hashBytes hashFraming (hashToBytes hash) <> headBytes 0 sizeWidth (fromIntegral size)

  hashBytes hashFraming bytes = case hashFraming of
    DefiniteBytes w -> headBytes 2 w (fromIntegral (BS.length bytes)) <> bytes
    Chunks chunks -> BS.singleton 0x5f <> chunksBytes bytes chunks <> BS.singleton 0xff

  chunksBytes bytes = \case
    [] -> BS.empty
    (len, w) : chunks ->
      let (chunk, rest) = BS.splitAt (fromIntegral len) bytes
       in headBytes 2 w (fromIntegral len) <> chunk <> chunksBytes rest chunks

ebRecipeReferences :: EbBytesRecipe -> [(TxHash, BytesSize)]
ebRecipeReferences (EbBytesRecipe _ refs) = [(hash, size) | RefRecipe (hash, _) (size, _) <- refs]

-- | A list or map of this major type and number of entries, around the bytes of
-- those entries.
framedBytes :: Word8 -> Framing -> Int -> BS.ByteString -> BS.ByteString
framedBytes major framing n entries = case framing of
  Definite width -> headBytes major width (fromIntegral n) <> entries
  Indefinite -> BS.singleton (major `shiftL` 5 .|. 31) <> entries <> BS.singleton 0xff

-- | A CBOR head of this major type and argument.
headBytes :: Word8 -> ArgBytes -> Word64 -> BS.ByteString
headBytes major width n = case width of
  Arg0
    | n < 24 -> BS.singleton (major `shiftL` 5 .|. fromIntegral n)
    | otherwise -> headBytes major Arg1 n
  Arg1
    | n < 0x100 -> argumentIn 24 1
    | otherwise -> headBytes major Arg2 n
  Arg2
    | n < 0x10000 -> argumentIn 25 2
    | otherwise -> headBytes major Arg4 n
  Arg4
    | n < 0x100000000 -> argumentIn 26 4
    | otherwise -> headBytes major Arg8 n
  Arg8 -> argumentIn 27 8
 where
  argumentIn info len =
    BS.pack $
      (major `shiftL` 5 .|. info) : [fromIntegral (n `shiftR` (8 * i)) | i <- [len - 1, len - 2 .. 0]]

-- | Decode a message with a codec that admits at most two txs.
decodeViaLeiosFetchCodec ::
  forall (st :: LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx).
  ActiveState st =>
  StateToken st ->
  CBOR.Encoding ->
  IO (Maybe (SomeMessage st))
decodeViaLeiosFetchCodec stok enc = do
  step <- decode codec stok
  either (const Nothing) Just <$> runDecoder [bytes] step
 where
  bytes = CBOR.toLazyByteString enc

  codec ::
    Codec
      (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)
      CBOR.DeserialiseFailure
      IO
      ByteString
  codec =
    codecLeiosFetch
      codecMaxTxs
      encodeLeiosPoint
      decodeLeiosPoint
      encodeSerialisedEndorserBlock
      decodeSerialisedEndorserBlock
      encodeLeiosTx
      decodeLeiosTx

-- | The codec's @maxTxs@: rounds up to the txs bitmap's one 64-bit chunk, so
-- a chunk index above 0 is past the bound.
codecMaxTxs :: Int
codecMaxTxs = 2

decodeMsgLeiosBlockTxsViaLeiosFetchCodec :: CBOR.Encoding -> IO (Maybe [LeiosTx])
decodeMsgLeiosBlockTxsViaLeiosFetchCodec enc =
  decodeViaLeiosFetchCodec SingBlockTxs enc
    <&> fmap (\case SomeMessage (MsgLeiosBlockTxs txs) -> V.toList txs)

decodeMsgLeiosBlockViaLeiosFetchCodec :: CBOR.Encoding -> IO (Maybe (Serialised EndorserBlock))
decodeMsgLeiosBlockViaLeiosFetchCodec enc =
  decodeViaLeiosFetchCodec SingBlock enc
    <&> fmap (\case SomeMessage (MsgLeiosBlock eb) -> eb)

-- | Decode a 'MsgLeiosBlockTxsRequest'.
decodeMsgLeiosBlockTxsRequestViaLeiosFetchCodec ::
  CBOR.Encoding -> IO (Maybe (LeiosPoint, TxsBitmap))
decodeMsgLeiosBlockTxsRequestViaLeiosFetchCodec enc =
  decodeViaLeiosFetchCodec SingIdle enc <&> \case
    Just (SomeMessage (MsgLeiosBlockTxsRequest p txsBitmap)) -> Just (p, txsBitmap)
    _ -> Nothing

decodeMsgLeiosBlockRequestViaLeiosFetchCodec :: CBOR.Encoding -> IO (Maybe LeiosPoint)
decodeMsgLeiosBlockRequestViaLeiosFetchCodec enc =
  decodeViaLeiosFetchCodec SingIdle enc <&> \case
    Just (SomeMessage (MsgLeiosBlockRequest p)) -> Just p
    _ -> Nothing

txsRequestKey :: CBOR.Encoding
txsRequestKey = CBOR.encodeWord 3

-- | 'onePoint', encoded as the codec writes it.
somePoint :: CBOR.Encoding
somePoint = encodeLeiosPoint (fst onePoint)

-- | A chunk entry naming the bitmap's second tx: eight bytes, 0x40 first.
-- 'codecMaxTxs' of 2 rounds up to a single, full 64-bit chunk (index 0).
chunk0 :: CBOR.Encoding
chunk0 = CBOR.encodeWord16 0 <> CBOR.encodeBytes (BS.pack (0x40 : replicate 7 0))

-- | A chunk entry just past the bitmap's last chunk index: with 'codecMaxTxs'
-- of 2 rounded up to one 64-bit chunk, chunk index 0 is the only valid one,
-- so index 1 is past the bound.
chunkPastBound :: CBOR.Encoding
chunkPastBound =
  CBOR.encodeWord16 1 <> CBOR.encodeBytes (BS.pack (0x40 : replicate 7 0))

-- | What 'chunk0' decodes to: the bitmap naming offset 1.
oneTxsBitmap :: TxsBitmap
oneTxsBitmap =
  either (error . show) id $ runExcept $ txsBitmapFromTxIndices codecMaxTxs (NEIntSet.singleton 1)

txsKey :: CBOR.Encoding
txsKey = CBOR.encodeWord 4

twoTxs :: [CBOR.Encoding]
twoTxs = map encodeLeiosTx [txA, txB]

txA, txB :: LeiosTx
txA = MkLeiosTx $ BS.pack [1]
txB = MkLeiosTx $ BS.pack [2, 2]

-- | An endorser block of one reference, and its encoding.
oneRefEb :: (EndorserBlock, CBOR.Encoding)
oneRefEb =
  ( mkEndorserBlock [(UnsafeHash (SBS.toShort hash), 100)]
  , definiteMap [reference hash]
  )
 where
  hash = BS.replicate 32 7

-- | An endorser block referencing one tx by a hash of this many bytes.
ebReferencing :: Int -> CBOR.Encoding
ebReferencing n = definiteMap [reference (BS.replicate n 7)]

-- | A reference to a tx of 100 bytes by these hash bytes.
reference :: BS.ByteString -> CBOR.Encoding
reference hash = CBOR.encodeBytes hash <> CBOR.encodeWord32 100

-- | A point with an endorser block hash of this many bytes.
pointOf :: Int -> CBOR.Encoding
pointOf n = indefinite [CBOR.encodeWord64 1, CBOR.encodeBytes (BS.replicate n 1)]

-- | A point, and its encoding as an indefinite-length list.
onePoint :: (LeiosPoint, CBOR.Encoding)
onePoint =
  ( MkLeiosPoint (SlotNo 1) hash
  , indefinite [CBOR.encodeWord64 1, toCBOR hash]
  )
 where
  hash :: EndorserBlockHash
  hash = UnsafeHash (SBS.replicate 32 1)
