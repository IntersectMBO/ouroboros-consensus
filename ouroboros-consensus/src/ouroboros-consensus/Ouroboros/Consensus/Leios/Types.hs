{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | The Leios types that the storage layer needs: hashes, points, endorser
-- block bodies and their sizes.
--
-- This is the slice of the Leios prototype's types that
-- "Ouroboros.Consensus.Storage.LeiosDB" depends on. The rest of the Leios
-- machinery (announcements, fetch, voting, certificates) extends this module
-- as it lands.
module Ouroboros.Consensus.Leios.Types
  ( -- * Hashes
    EndorserBlockHash
  , RankingBlockHash (..)
  , toRankingBlockHash
  , TxHash

    -- * Transactions
  , LeiosTx (..)
  , hashLeiosTx
  , encodeLeiosTx
  , decodeLeiosTx

    -- * Points
  , LeiosPoint (..)
  , encodeLeiosPoint
  , decodeLeiosPoint
  , prettyLeiosPoint

    -- * Elections
  , ElectionId (..)

    -- * Votes
  , LeiosVote (..)
  , encodeLeiosVote
  , decodeLeiosVote

    -- * Endorser blocks
  , BytesSize
  , EndorserBlock -- opaque
  , TxOffset
  , TxLocation (..)
  , LeiosMempoolTxs (..)
  , mkEndorserBlock
  , endorserBlockFromTxBytes
  , ForgedEndorserBlock
  , forgedEbBody
  , forgedEbTxs
  , forgedEbTxsProtVer
  , forgeLeiosEb
  , SerialisedEndorserBlock (..)
  , endorserBlockHash
  , endorserBlockReferences
  , encodeEndorserBlock
  , Serialised (..)
  , endorserBlockBytes
  , serialiseEndorserBlock
  , deserialiseEndorserBlock
  , hashSerialisedEndorserBlock
  , encodeSerialisedEndorserBlock
  , decodeSerialisedEndorserBlock
  , sizeEndorserBlockReference
  , encodeEndorserBlockSize
  , minCborInCborFramingBytesSize
  , LeiosEbByteSizes (..)
  , SizeRole (..)
  , leiosEbByteSizes
  , idLeiosEbByteSizesLimit
  , smallestReferencedTxSize
  , referencesCapacity
  , maxEndorserBlockBytesSize
  , maxTxsPerEndorserBlock

    -- * Header checks
  , milliseconds32ToNominalDiffTime
  , minCertificationSlot
  ) where

import Cardano.Binary (FromCBOR (..), ToCBOR (..), decodeNestedCborBytes, encodeNestedCborBytes)
import Cardano.Binary.FixedSizeCodec (decodeFixedSized, encodeFixedSized)
import Cardano.Crypto.Hash
  ( Hash
  , castHash
  , hashFromBytesShort
  , hashSize
  , hashToBytes
  , hashToStringAsHex
  , hashWith
  )
import Cardano.Crypto.Leios (LeiosSeatId (..), LeiosSignature)
import Cardano.Crypto.Util (SignableRepresentation (..))
import Cardano.Ledger.BaseTypes (Milliseconds32 (..))
import Cardano.Ledger.Binary
  ( DecCBOR (..)
  , DecoderError (..)
  , decodeFullAnnotator
  )
import Cardano.Ledger.Binary.Plain (decodeRecordNamed)
import Cardano.Ledger.Core (Era, eraProtVerLow)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import qualified Cardano.Ledger.Dijkstra.Block.Endorser as Ledger
import Cardano.Ledger.Hashes
  ( EraIndependentBlockHeader
  , EraIndependentEbReferences
  , EraIndependentTx
  , HASH
  , SafeToHash (originalBytes, originalBytesSize)
  , extractHash
  , hashAnnotated
  , unsafeMakeSafeHash
  )
import Cardano.Ledger.Keys (KeyHash, KeyRole (BlockIssuer))
import Cardano.Slotting.Slot (SlotNo (..))
import Cardano.Slotting.Time (SlotLength, slotLengthToMillisec)
import Codec.CBOR.Decoding (Decoder)
import qualified Codec.CBOR.Decoding as CBOR
import Codec.CBOR.Encoding (Encoding)
import qualified Codec.CBOR.Encoding as CBOR
import Codec.Serialise (Serialise (..))
import Control.DeepSeq (NFData)
import Control.Monad (when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (toList)
import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Text as T
import Data.Time (NominalDiffTime)
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import qualified GHC.IsList as IsList
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.Block.Abstract (ConvertRawHash (toShortRawHash), HeaderHash)
import Ouroboros.Consensus.Ledger.SupportsMempool (ByteSize32 (..), VersionWord16)
import Ouroboros.Consensus.Util (ShowProxy (..))
import Ouroboros.Network.Block (Serialised (..))

-- * Hashes

-- | The hash of an endorser block, as ranking blocks announce it.
type EndorserBlockHash = Hash HASH EraIndependentEbReferences

-- | The hash of a ranking block's header, which votes sign.
--
-- Ranking blocks are Praos blocks, whose 'HeaderHash' depends on 'blk'. Use
-- 'toRankingBlockHash' to convert it to this monomorphic type.
newtype RankingBlockHash = MkRankingBlockHash
  { unRankingBlockHash :: Hash HASH EraIndependentBlockHeader
  }
  deriving stock (Eq, Ord, Generic)
  deriving newtype (Show, NoThunks, ToCBOR, FromCBOR)

-- | Used by Leios voting, which signs the hash's bytes.
instance SignableRepresentation RankingBlockHash where
  getSignableRepresentation = hashToBytes . unRankingBlockHash

-- | Convert a ranking block's 'HeaderHash'. It must be the same length as a
-- 'RankingBlockHash', ie 32 bytes.
--
-- TODO Rule out a 'HeaderHash' of another size at compile time, as Peras does
-- with @HashSize blk ~ 32@, without requiring it of every 'RunNode' block.
toRankingBlockHash :: ConvertRawHash blk => Proxy blk -> HeaderHash blk -> RankingBlockHash
toRankingBlockHash p h =
  MkRankingBlockHash $
    fromMaybe (error "toRankingBlockHash: header hash of the wrong size") $
      hashFromBytesShort (toShortRawHash p h)

-- | The hash of a transaction an endorser block references. It hashes all of the
-- transaction's bytes, witnesses included, unlike the ledger's @TxId@ and so
-- the mempool's 'Ouroboros.Consensus.Ledger.SupportsMempool.GenTxId', which
-- hash only the transaction's body.
--
-- In particular, if two txs have the same 'TxHash', then those txs are
-- byte-equivalent, completely indistinguishable. That's not true for
-- 'Ouroboros.Consensus.Ledger.SupportsMempool.GenTxId', which is why Leios EBs
-- refer to txs by 'TxHash' instead of by @TxId@.
type TxHash = Hash HASH EraIndependentTx

-- * Transactions

-- | A Leios transaction, as the CBOR bytes of the ledger's transaction.
--
-- Its codec wraps those bytes as CBOR-in-CBOR, so receiving a transaction does
-- not decode it.
--
-- TODO ChainSel and Leios voting will need a way to actually decode the
-- transaction: a per-block-type decoder that takes the ledger state resulting
-- from the announcing ranking block, whose era is the one the endorser block
-- was announced in.
newtype LeiosTx = MkLeiosTx {leiosTxBytes :: ByteString}
  deriving stock (Eq, Show)
  deriving newtype NFData

instance ShowProxy LeiosTx where showProxy _ = "LeiosTx"

-- | The hash an endorser block names this transaction by.
hashLeiosTx :: LeiosTx -> TxHash
hashLeiosTx (MkLeiosTx bytes) = castHash $ hashWith @HASH id bytes

encodeLeiosTx :: LeiosTx -> Encoding
encodeLeiosTx (MkLeiosTx bytes) = encodeNestedCborBytes (BSL.fromStrict bytes)

decodeLeiosTx :: Decoder s LeiosTx
decodeLeiosTx = MkLeiosTx <$> decodeNestedCborBytes

-- * Points

-- | Uniquely identifies an endorser block in Leios. Could use 'Block SlotNo
-- EndorserBlockHash' eventually, but a dedicated type is better to explore.
data LeiosPoint = MkLeiosPoint {pointSlotNo :: SlotNo, pointEbHash :: EndorserBlockHash}
  deriving stock (Eq, Ord, Generic)
  deriving anyclass NoThunks

instance ShowProxy LeiosPoint where showProxy _ = "LeiosPoint"

instance Show LeiosPoint where
  show = prettyLeiosPoint

encodeLeiosPoint :: LeiosPoint -> Encoding
encodeLeiosPoint (MkLeiosPoint ebSlot ebHash) =
  CBOR.encodeListLen 2
    <> encode ebSlot
    <> toCBOR ebHash

decodeLeiosPoint :: Decoder s LeiosPoint
decodeLeiosPoint =
  decodeRecordNamed (T.pack "LeiosPoint") (const 2) $
    MkLeiosPoint <$> decode <*> fromCBOR

prettyLeiosPoint :: LeiosPoint -> String
prettyLeiosPoint (MkLeiosPoint (SlotNo slotNo) ebHash) =
  "(" ++ show slotNo ++ ", " ++ hashToStringAsHex ebHash ++ ")"

-- * Elections

-- | A ranking block leadership election: a slot and the pool it elected.
--
-- This is unrelated to the 'Ouroboros.Consensus.Committee.Crypto.ElectionId'
-- type family, which identifies an election of a voting committee. We do not
-- anticipate a module using both.
--
-- The derived 'Ord' orders by slot first, which pruning relies on.
data ElectionId = ElectionId
  { electionSlot :: !SlotNo
  , electionElectee :: !(KeyHash BlockIssuer)
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass NoThunks

-- * Votes

-- | A vote for a Leios announcement.
data LeiosVote = MkLeiosVote
  { voteAnnouncingRbHash :: !RankingBlockHash
  -- ^ the 'HeaderHash' of the ranking block ('s header) that carries the
  -- announcement
  , voteSeatId :: !LeiosSeatId
  -- ^ the voter's seat in the committee
  , voteSignature :: !LeiosSignature
  -- ^ The voter's signature of 'voteAnnouncingRbHash'.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

instance ShowProxy LeiosVote where showProxy _ = "LeiosVote"

encodeLeiosVote :: LeiosVote -> Encoding
encodeLeiosVote (MkLeiosVote rbHash seat signature) =
  CBOR.encodeListLen 3
    <> toCBOR rbHash
    <> CBOR.encodeWord16 (leiosSeatIndex seat)
    <> encodeFixedSized signature

decodeLeiosVote :: Decoder s LeiosVote
decodeLeiosVote =
  decodeRecordNamed (T.pack "LeiosVote") (const 3) $
    MkLeiosVote <$> fromCBOR <*> (LeiosSeatId <$> CBOR.decodeWord16) <*> decodeFixedSized

-- * Endorser blocks

type BytesSize = Word32

-- | An endorser block in the Leios overlay protocol. It endorses transactions
-- by naming a list of 'TxHash' and 'BytesSize' pairs. Construct using
-- 'mkEndorserBlock'.
--
-- A compatibility layer over the ledger's 'Ledger.EbReferences': consensus
-- sees only this module's functions, never the ledger's representation.
--
-- Fixing the era to 'DijkstraEra' is fine: There is only one format right now
-- and that was introduced in Dijkstra. Should a future era switch to a
-- different format, we will abstract over the respective formats and will be
-- able to tell which era we are in when decoding the EndorserBlock from the
-- wire or from disk.
newtype EndorserBlock = MkEndorserBlock (Ledger.EbReferences DijkstraEra)
  deriving stock Generic
  deriving newtype (Eq, Show, NFData, NoThunks)

instance ShowProxy EndorserBlock where showProxy _ = "EndorserBlock"

-- | An endorser block naming these transactions, in this order.
mkEndorserBlock :: [(TxHash, BytesSize)] -> EndorserBlock
mkEndorserBlock =
  MkEndorserBlock
    . Ledger.EbReferences
    . IsList.fromList
    . map (\(txHash, txSize) -> (unsafeMakeSafeHash txHash, txSize))

-- | The endorser block naming the transactions with these bytes, in this
-- order. It names each by the 'TxHash' and the length of its bytes.
endorserBlockFromTxBytes :: NonEmpty ByteString -> EndorserBlock
endorserBlockFromTxBytes =
  mkEndorserBlock . map reference . toList
 where
  reference :: ByteString -> (TxHash, BytesSize)
  reference bytes = (hashLeiosTx (MkLeiosTx bytes), fromIntegral $ BS.length bytes)

-- | The position of a transaction in its endorser block.
type TxOffset = Int

-- | Where a transaction's durable bytes live: the point of an endorser block
-- that references it, and its offset there. A later endorser block referencing
-- the same transaction copies the bytes from there rather than fetching them
-- again. A stale location is harmless: if the bytes are gone, nothing is
-- copied and the transaction is fetched.
data TxLocation = MkTxLocation !LeiosPoint !TxOffset
  deriving stock (Eq, Show)

-- | Transactions the Mempool holds, by the hash an endorser block references
-- them by, with the one major protocol version it validated them all under.
--
-- Both fields are strict, so that building one evaluates them, rather than
-- keeping alive what they were computed from.
data LeiosMempoolTxs a = MkLeiosMempoolTxs
  { lmtByHash :: !(Map TxHash a)
  , lmtValidatedUnder :: !VersionWord16
  }

-- | An endorser block that this node forged, with the bytes of its
-- transactions. Only 'forgeLeiosEb' builds it, so that the bytes always match
-- the references.
data ForgedEndorserBlock = ForgedEndorserBlock
  { forgedEbBody :: !EndorserBlock
  , forgedEbTxs :: !(NonEmpty ByteString)
  -- ^ The bytes of the transactions that 'forgedEbBody' references, in the
  -- same order.
  , forgedEbTxsProtVer :: !VersionWord16
  -- ^ The major protocol version the forge validated those transactions under.
  }
  deriving stock (Show, Eq)

-- | The endorser block that references the given transactions, in the given
-- order, validated under this major protocol version. The reference to a
-- transaction holds the Blake2b-256 hash and the length of its bytes.
forgeLeiosEb :: VersionWord16 -> NonEmpty ByteString -> ForgedEndorserBlock
forgeLeiosEb protVer txBytes =
  ForgedEndorserBlock
    { forgedEbBody = endorserBlockFromTxBytes txBytes
    , forgedEbTxs = txBytes
    , forgedEbTxsProtVer = protVer
    }

-- | An endorser block as the LeiosDB stores it: the bytes of its endorsement
-- and of the transactions that names, in order.
--
-- TODO: This name is deliberate with the intention rename the `EndorserBlock`
-- (`Serialised` or not) as the "Endorsement". The endorsement + its transaction
-- (closure) becomes then the EndorserBlock.
data SerialisedEndorserBlock = MkSerialisedEndorserBlock
  { serialisedEndorsement :: !(Serialised EndorserBlock)
  , serialisedTransactions :: ![LeiosTx]
  }

-- | The hash ranking blocks announce for the endorser block: that of its
-- encoding.
endorserBlockHash :: EndorserBlock -> EndorserBlockHash
endorserBlockHash (MkEndorserBlock references) = extractHash $ hashAnnotated references

-- | The transactions an endorser block names, in order.
endorserBlockReferences :: EndorserBlock -> [(TxHash, BytesSize)]
endorserBlockReferences (MkEndorserBlock (Ledger.EbReferences references)) =
  map (\(txHash, txSize) -> (extractHash txHash, txSize)) $ IsList.toList references

-- | The bytes one reference occupies for a transaction of the given size: the
-- hash and the size, exactly as 'encodeEndorserBlock' writes them.
--
-- Also used on the Dijkstra transaction measure, so the mempool charges a
-- transaction what it will actually cost in the reference list rather than an
-- approximation of it.
sizeEndorserBlockReference :: ByteSize32 -> ByteSize32
sizeEndorserBlockReference (ByteSize32 txSize) =
  ByteSize32 $ cborBytesSize txHashSize + cborIntBytesSize txSize
 where
  txHashSize = fromIntegral (hashSize (Proxy @HASH))

  cborBytesSize len = cborIntBytesSize len + len

-- | Encode an endorser block as the ledger does: a CBOR map from each
-- transaction hash to the size of that transaction.
--
-- The mempool charges each transaction 'sizeEndorserBlockReference', and
-- 'referencesCapacity' subtracts the framing around the references. If the
-- encoding changes, both must change with it.
encodeEndorserBlock :: EndorserBlock -> Encoding
encodeEndorserBlock (MkEndorserBlock references) =
  toCBOR references

-- | The bytes 'encodeEndorserBlock' writes: those the endorser block was
-- received in, or the ledger's encoding of one this node built. They are what
-- the LeiosDB stores.
endorserBlockBytes :: EndorserBlock -> ByteString
endorserBlockBytes (MkEndorserBlock references) = originalBytes references

-- | The 'endorserBlockBytes', as LeiosFetch sends them CBOR-in-CBOR, so
-- neither a server nor the codec decodes an endorser block.
serialiseEndorserBlock :: EndorserBlock -> Serialised EndorserBlock
serialiseEndorserBlock = Serialised . BSL.fromStrict . endorserBlockBytes

-- | The inverse of 'serialiseEndorserBlock', decoding at the ledger version
-- of the given era. The bytes carry no version: whoever decodes them knows the
-- era, from the slot of the announcement and the ledger state at it, as the
-- fetch logic does for a received endorser block, and voting and block
-- application for a stored one.
--
-- Like the ledger, it rejects an empty map of transaction references and one
-- naming a transaction twice. It also rejects bytes exceeding
-- 'maxEndorserBlockBytesSize' without decoding them.
--
-- The endorser block keeps these bytes, so its hash and encoding are of the
-- bytes received.
deserialiseEndorserBlock ::
  forall era proxy.
  Era era =>
  proxy era ->
  Serialised EndorserBlock ->
  Either DecoderError EndorserBlock
deserialiseEndorserBlock _ (Serialised bytes)
  | BSL.length bytes > fromIntegral maxEndorserBlockBytesSize =
      Left $
        DecoderErrorCustom ebLabel $
          T.pack $
            "endorser block of "
              <> show (BSL.length bytes)
              <> " bytes exceeds "
              <> show maxEndorserBlockBytesSize
  | otherwise =
      MkEndorserBlock <$> decodeFullAnnotator (eraProtVerLow @era) ebLabel decCBOR bytes
 where
  ebLabel = T.pack "EndorserBlock"

-- | The hash 'endorserBlockHash' gives the endorser block of these bytes,
-- without decoding them: a client checks it against the point it requested
-- before it decodes anything.
hashSerialisedEndorserBlock :: Serialised EndorserBlock -> EndorserBlockHash
hashSerialisedEndorserBlock (Serialised bytes) = castHash $ hashWith @HASH id (BSL.toStrict bytes)

-- | An endorser block's bytes as LeiosFetch sends them:
-- @#6.24(bytes .cbor eb_references)@.
encodeSerialisedEndorserBlock :: Serialised EndorserBlock -> Encoding
encodeSerialisedEndorserBlock (Serialised bytes) = encodeNestedCborBytes bytes

-- | The inverse of 'encodeSerialisedEndorserBlock'. It rejects bytes exceeding
-- 'maxEndorserBlockBytesSize' after reading them, which 'byteLimitsLeiosFetch'
-- bounds, and decodes nothing within them.
decodeSerialisedEndorserBlock :: Decoder s (Serialised EndorserBlock)
decodeSerialisedEndorserBlock = do
  bytes <- decodeNestedCborBytes
  when (BS.length bytes > fromIntegral maxEndorserBlockBytesSize) $
    fail $
      "endorser block of "
        <> show (BS.length bytes)
        <> " bytes exceeds "
        <> show maxEndorserBlockBytesSize
  pure $ Serialised (BSL.fromStrict bytes)

-- | The most bytes 'encodeEndorserBlock' writes besides the references, for an
-- endorser block that 'mkEndorserBlock' built: its map header. Each
-- reference's own CBOR headers count towards 'sizeEndorserBlockReference'
-- instead. The map header widens with the reference count as
-- 'cborIntBytesSize' does, never narrowing, and the count fits 'BytesSize', so
-- the header of 'maxBound' references is the widest.
maxFramingSize :: BytesSize
maxFramingSize = cborIntBytesSize (maxBound :: BytesSize)

-- | The references capacity a @maxEndorserBlockReferencesSize@ parameter
-- yields: the parameter minus the framing 'encodeEndorserBlock' writes ahead of the
-- references. A parameter smaller than the framing exhausts the capacity, so
-- no reference fits, rather than wrapping around to \"no limit\".
referencesCapacity :: BytesSize -> BytesSize
referencesCapacity paramLimit = paramLimit - min paramLimit maxFramingSize

-- | The design ceiling on an endorser block's encoding: what the node will
-- forge, serve and size its buffers for.
--
-- TODO Nothing yet keeps the @maxEndorserBlockReferencesSize@ protocol
-- parameter within it, so a larger value would let an honest peer send an
-- endorser block that 'deserialiseEndorserBlock' rejects. Make it the
-- constitution's guardrail on that parameter, and refuse to run with a
-- parameter above it.
maxEndorserBlockBytesSize :: BytesSize
maxEndorserBlockBytesSize = 600 * 1000

-- | The most transactions an endorser block may name, given
-- 'maxEndorserBlockBytesSize'. Each reference takes at least as many bytes as
-- 'sizeEndorserBlockReference' charges a transaction of size 0, however it is
-- encoded.
--
-- It derives from the design ceiling and not from the protocol parameter,
-- since the buffers it sizes are allocated before any ledger state is in reach.
maxTxsPerEndorserBlock :: Int
maxTxsPerEndorserBlock =
  fromIntegral $ maxEndorserBlockBytesSize `div` minItemSize
 where
  ByteSize32 minItemSize = sizeEndorserBlockReference (ByteSize32 0)

-- | The size of 'encodeEndorserBlock': of the bytes the endorser block was
-- received in, or of the ledger's encoding of one this node built.
encodeEndorserBlockSize :: EndorserBlock -> BytesSize
encodeEndorserBlockSize (MkEndorserBlock references) = fromIntegral $ originalBytesSize references

-- | The byte sizes of an endorser block that the ledger bounds: its body's,
-- and the largest and total sizes of the transactions it references. The index
-- says whether these are the ledger's limits, as of a slot, which LeiosFetch holds an
-- endorser block to, or an endorser block's actual sizes.
--
-- The ledger bounds an endorser block in other ways too, such as the most
-- execution units its transactions may take (@maxEndorserBlockExUnits@). Those
-- are not LeiosFetch's to enforce: they concern what the transactions do, which
-- is judged once they are applied, after LeiosFetch has fetched them.
data LeiosEbByteSizes (r :: SizeRole) = MkLeiosEbByteSizes
  { lebBodySize :: !BytesSize
  -- ^ the size of the body, as 'encodeEndorserBlock' encodes it
  , lebMaxSizeOfReferencedTx :: !Word64
  -- ^ the largest serialized transaction the body references, or zero for an
  -- empty body.
  , lebTxsSize :: !Word64
  -- ^ the total size of the transactions the body references. We use Word64 so
  -- we can always safely compute this, /even for invalid EBs/. Our CBOR
  -- decoders will reject any EB body that is enough bytes to include enough
  -- Word32 sizes to overflow Word64.
  }
  deriving stock (Eq, Show, Bounded, Generic)
  deriving anyclass NoThunks

-- | Which sizes a 'LeiosEbByteSizes' holds.
data SizeRole
  = -- | the most the ledger admits for the corresponding slot
    SizeLimit
  | -- | an endorser block's own
    SizeActual

leiosEbByteSizes :: EndorserBlock -> LeiosEbByteSizes SizeActual
leiosEbByteSizes eb =
  MkLeiosEbByteSizes
    (encodeEndorserBlockSize eb)
    ( Foldable.foldl'
        (\largest (_txHash, size) -> max largest (fromIntegral size))
        0
        (endorserBlockReferences eb)
    )
    (sum [fromIntegral size | (_txHash, size) <- endorserBlockReferences eb])

-- | 'id', to fix the index where a 'LeiosEbByteSizes' is built and nothing else
-- fixes it.
idLeiosEbByteSizesLimit :: LeiosEbByteSizes SizeLimit -> LeiosEbByteSizes SizeLimit
idLeiosEbByteSizesLimit = id

-- | The smallest transaction size the endorser block declares, or maxBound
-- for an empty body: vacuously above any lower bound, as the empty body's
-- zero 'lebMaxSizeOfReferencedTx' is vacuously below any upper one.
smallestReferencedTxSize :: EndorserBlock -> Word64
smallestReferencedTxSize eb =
  Foldable.foldl'
    (\smallest (_txHash, size) -> min smallest (fromIntegral size))
    maxBound
    (endorserBlockReferences eb)

-- | Length of a unsigned integer if it were encoded in a "flattened format".
-- See 'encodeInteger'.
cborIntBytesSize :: Integral i => i -> BytesSize
cborIntBytesSize n
  | n < 24 = 1
  | n < 0x100 = 2
  | n < 0x10000 = 3
  | otherwise = 5

-- | The conservative /minimal/ framing that wrapping a payload of this size
-- in CBOR-in-CBOR adds: two bytes for the tag 24, one byte for the byte
-- string's herald, and the minimal number of bytes for its /definite/ length
-- -- none below 24 bytes, one below 256, and so on ('cborIntBytesSize'
-- counts the herald and the length bytes together). All CBOR byte strings in
-- the Consensus layer are definite-length. An encoder may lawfully write
-- wider heads; whoever uses this function assumes it does not.
minCborInCborFramingBytesSize :: BytesSize -> BytesSize
minCborInCborFramingBytesSize size = 2 + cborIntBytesSize size

-- * Header checks

-- | A duration the ledger gives in milliseconds.
milliseconds32ToNominalDiffTime :: Milliseconds32 -> NominalDiffTime
milliseconds32ToNominalDiffTime (Milliseconds32 ms) = fromIntegral ms / 1000

-- | The earliest slot at which a block may certify an endorser block announced
-- in the given slot.
--
-- The announcement, voting and diffusion periods must all have elapsed. They
-- are wall-clock durations, so the gap rounds up to whole slots: a block is
-- forged at its slot's onset, so the answer is the first slot whose onset is far
-- enough after the announcement.
minCertificationSlot ::
  SlotLength ->
  -- | Announcement period length
  Milliseconds32 ->
  -- | Vote period length
  Milliseconds32 ->
  -- | Diffusion period length
  Milliseconds32 ->
  -- | Slot of the announcing block
  SlotNo ->
  SlotNo
minCertificationSlot slotLength announcement vote diffusion announcingSlot =
  announcingSlot + SlotNo (fromIntegral ((totalMs + slotMs - 1) `div` slotMs))
 where
  totalMs = 3 * ms announcement + ms vote + ms diffusion
  ms = toInteger . unMilliseconds32
  slotMs = case slotLengthToMillisec slotLength of
    0 -> error "minCertificationSlot: zero slot length"
    n -> n
