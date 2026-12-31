{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What a consensus protocol says about the Leios announcement a header may
-- carry.
module Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , decodeLeiosAnnouncement
  , encodeLeiosAnnouncement
  , LeiosLedgerView (..)
  , leiosEbByteSizeBounds
  , leiosReferencedTxSizeBound
  , CertRbInfo (..)
  , LeiosProtocol (..)
  , NotCertifiable (..)
  , OCINStaleness (..)
  , defaultGetCertifiableLeiosAnnouncement
  , WhyNotCertifiable (..)
  , defaultGetContainsLeiosCert
  , defaultGetLeiosKeys
  , defaultGetLeiosLedgerView
  , defaultLeiosAnnouncementToCertify
  , defaultValidateLeiosAnnouncement
  , defaultGetLeiosAnnouncement
  ) where

import Cardano.Binary (FromCBOR (..), ToCBOR (..))
import Cardano.Crypto.Leios (LeiosSigningKey)
import Cardano.Ledger.BaseTypes (Milliseconds32, UnitInterval)
import Cardano.Ledger.Binary.Plain (decodeRecordNamed)
import Cardano.Ledger.Keys (KeyHash, KeyRole (BlockIssuer))
import Cardano.Ledger.State (LeiosCommittee)
import qualified Codec.CBOR.Decoding as CBOR
import qualified Codec.CBOR.Encoding as CBOR
import Control.Monad.Except (Except)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.Block.Abstract (SlotNo)
import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , EndorserBlockHash
  , LeiosEbByteSizes (..)
  , SizeRole (..)
  )
import Ouroboros.Consensus.Protocol.Abstract
import Ouroboros.Consensus.Ticked (Ticked)

-- | The announcement a header carries, as its protocol view gives it.
data LeiosAnnouncement = MkLeiosAnnouncement
  { announcementElectee :: !(KeyHash BlockIssuer)
  -- ^ the hash of the elected pool's cold verification key; with the header's
  -- slot, this identifies the election
  , announcementEbHash :: !EndorserBlockHash
  , announcementEbSize :: !BytesSize
  -- ^ the announced endorser block's size
  --
  -- LeiosFetch takes a certifying ranking block's ChainSync @MsgRollForward@
  -- as an offer of the endorser block it certifies, at this size.
  --
  -- TODO Leios voting will confirm that the size is accurate. Until then, if
  -- it is not, a peer that serves the endorser block at its true size loses its
  -- connection, though the node keeps the bytes.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

encodeLeiosAnnouncement :: LeiosAnnouncement -> CBOR.Encoding
encodeLeiosAnnouncement (MkLeiosAnnouncement electee ebHash ebSize) =
  CBOR.encodeListLen 3 <> toCBOR electee <> toCBOR ebHash <> CBOR.encodeWord32 ebSize

decodeLeiosAnnouncement :: CBOR.Decoder s LeiosAnnouncement
decodeLeiosAnnouncement =
  decodeRecordNamed (T.pack "LeiosAnnouncement") (const 3) $
    MkLeiosAnnouncement <$> fromCBOR <*> fromCBOR <*> CBOR.decodeWord32

-- | Why the next header may certify no announcement.
data WhyNotCertifiable
  = -- | The most recently applied header carried none.
    NothingAnnounced
  | -- | It was announced in the previous era, and an endorser block may not be
    -- certified across an era boundary.
    AnnouncedInPreviousEra
  | -- | It was announced in the previous epoch, and an endorser block may not be
    -- certified across an epoch boundary.
    --
    -- (This restriction avoids some engineering complexity that wouldn't be
    -- worthwhile, since this restriction only loses one EB opportunity per
    -- epoch.)
    AnnouncedInPreviousEpoch
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

-- | Keeps the more specific reason: 'NothingAnnounced', then
-- 'AnnouncedInPreviousEra', then 'AnnouncedInPreviousEpoch'.
--
-- An era boundary is also an epoch boundary, and either may be crossed first,
-- so neither may trample the other's more specific reason.
instance Semigroup WhyNotCertifiable where
  (<>) = minBy specificityRank
   where
    minBy f a b = if f a > f b then b else a

    specificityRank = \case
      NothingAnnounced -> 0 :: Word -- most specific
      AnnouncedInPreviousEra -> 1
      AnnouncedInPreviousEpoch -> 2 -- least specific

-- | Why a header at a given slot may not certify an endorser block.
data NotCertifiable
  = -- | Its predecessor's state holds no announcement it may certify.
    NoCertifiableAnnouncement !WhyNotCertifiable
  | -- | The announcement, voting and diffusion periods have not all elapsed
    -- since the announcement.
    TooYoung
      !SlotNo -- Slot of the announcing block
      !SlotNo -- Earliest slot in which a header may certify
  deriving stock (Eq, Show)

-- | The Leios parameters a ledger view carries.
--
-- The periods are durations, as the protocol parameters define them; they need
-- not be whole numbers of slots.
data LeiosLedgerView = MkLeiosLedgerView
  { llvCommittee :: !LeiosCommittee
  -- ^ who may vote this epoch, and with what weight
  , llvQuorumStakeThreshold :: !UnitInterval
  -- ^ the weight a certificate must accumulate
  , llvAnnouncementPeriod :: !Milliseconds32
  -- ^ L_hdr, the announcement period
  , llvVotePeriod :: !Milliseconds32
  -- ^ L_vote, the voting period
  , llvDiffusionPeriod :: !Milliseconds32
  -- ^ L_diff, the diffusion period
  , llvMaxEbBodySize :: !BytesSize
  -- ^ the largest endorser block the ledger admits, not counting its
  -- transactions
  , llvMaxTxSize :: !BytesSize
  -- ^ the largest transaction size permitted by the ledger's maxTxSize check
  , llvMaxEbTxsSize :: !BytesSize
  -- ^ the largest total size of the transactions an endorser block references
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

-- | What checking the Leios certificate in a block takes, beyond the block
-- itself: the slot of the block's predecessor, the announcement the
-- certificate certifies, which that predecessor made, and the Leios part of
-- the ledger view at the block's slot, which seats the committee that signed
-- the certificate.
data CertRbInfo = MkCertRbInfo
  { crbPredecessorSlot :: !SlotNo
  , crbCertifiedAnnouncement :: !LeiosAnnouncement
  , crbLeiosLedgerView :: !LeiosLedgerView
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

-- | What bounds the serialized size an endorser block may declare for a
-- reference to a transaction, given the ledger's maxTxSize: one percent
-- above it. This is an early lumpiness check: maxTxSize is assumed to be at
-- least 1 kB, so the margin covers the small CBOR size differences between
-- the declared serialized size and what the ledger measures. The ledger
-- still applies its exact sizeTxF check during validation.
--
-- Widen before multiplying, since maxTxSize itself can technically fill a
-- Word32.
leiosReferencedTxSizeBound :: Word32 -> Word64
leiosReferencedTxSizeBound maxTxSize =
  (fromIntegral :: Word32 -> Word64) maxTxSize * 101 `div` 100

-- TODO(bladyjoker): consider clamping each of these bounds to the
-- implementation's hardcoded limits: the design ceiling
-- 'Ouroboros.Consensus.Leios.Types.maxEndorserBlockBytesSize' for the body,
-- and, for a transaction, the most one LeiosFetch reply can carry
-- ('maxLeiosTxsRequestBytesSize' less its framing). The ledger enacting
-- parameters above those limits is treated as impossible, but a clamp would
-- make that event degrade gracefully -- endorser blocks held to what the
-- implementation can actually diffuse -- instead of overflowing buffers sized
-- off the ceilings or making clients emit requests no conforming reply can
-- answer.
leiosEbByteSizeBounds :: LeiosLedgerView -> LeiosEbByteSizes SizeLimit
leiosEbByteSizeBounds llv =
  MkLeiosEbByteSizes
    (llvMaxEbBodySize llv)
    (leiosReferencedTxSizeBound (llvMaxTxSize llv))
    ((fromIntegral :: Word32 -> Word64) (llvMaxEbTxsSize llv))

-- | Whether an announcement's operational certificate issue number (OCIN) is
-- at least the one our immutable tip records for its issuer.
--
-- A stale one is accepted from the peer but neither processed nor relayed; see
-- 'validateLeiosAnnouncement'.
data OCINStaleness = FreshOCIN | StaleOCIN
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

class ConsensusProtocol p => LeiosProtocol p where
  -- | The announcement carried by the header with this view, if any.
  getLeiosAnnouncement :: proxy p -> ValidateView p -> Maybe LeiosAnnouncement

  -- | Whether the block whose header has this view contains a Leios
  -- certificate, which certifies the endorser block its predecessor announced.
  getContainsLeiosCert :: proxy p -> ValidateView p -> Bool

  -- | The announcement that a block extending a chain with this state may
  -- certify, if any.
  --
  -- If a valid header claims that its block contains a Leios certificate, then
  -- that certificate certifies exactly this announcement. Ticking the state can
  -- still rule it out, at an epoch boundary for example.
  --
  -- Use this only for a header that header validation accepted. It does not
  -- tick the state, so it does not apply the checks that depend on the slot.
  -- To decide whether a new block can certify, use
  -- 'leiosAnnouncementToCertify'.
  getCertifiableLeiosAnnouncement :: proxy p -> ChainDepState p -> Maybe LeiosAnnouncement

  -- | The BLS keys to vote with, of the node's credentials to lead.
  --
  -- A list, as in a key rotation the credentials hold the old and the new key:
  -- an epoch's committee comes from an earlier stake snapshot, so the node
  -- keeps voting with whichever key that committee holds. A bundle of several
  -- pools' keys works the same way.
  getLeiosKeys :: proxy p -> CanBeLeader p -> [LeiosSigningKey]

  -- | The protocol-level validation of a relayed announcement's header, done
  -- out of context: against the immutable tip's chain-dependent state ticked to
  -- the header's slot, rather than against the header's predecessor.
  --
  -- Since that state may lag, a check our lag could spuriously fail must not
  -- reject; a counter that is merely behind instead yields 'StaleOCIN'.
  --
  -- Only called for a view that carries an announcement.
  validateLeiosAnnouncement ::
    ConsensusConfig p ->
    ValidateView p ->
    SlotNo ->
    Ticked (ChainDepState p) ->
    Except (ValidationErr p) OCINStaleness

  -- | The announcement a header at this slot may certify, or why it may
  -- certify none, given its predecessor's chain-dependent state ticked to
  -- that slot.
  --
  -- The protocol's header validation rejects a header that contains a Leios
  -- certificate exactly when this gives 'Left', so a forger that asks first
  -- never forges a header that its own validation rejects. Unlike
  -- 'getCertifiableLeiosAnnouncement', this also applies the checks that
  -- depend on the slot.
  leiosAnnouncementToCertify ::
    ConsensusConfig p ->
    SlotNo ->
    Ticked (ChainDepState p) ->
    Either NotCertifiable LeiosAnnouncement

  -- | The Leios parameters this ledger view carries, or 'Nothing' if the
  -- protocol has no Leios.
  getLeiosLedgerView :: proxy p -> LedgerView p -> Maybe LeiosLedgerView

-- | 'getLeiosAnnouncement' for a protocol whose headers never carry an
-- announcement.
defaultGetLeiosAnnouncement :: proxy p -> ValidateView p -> Maybe LeiosAnnouncement
defaultGetLeiosAnnouncement _proxy _view = Nothing

-- | 'getContainsLeiosCert' for a protocol whose blocks never contain a Leios
-- certificate.
defaultGetContainsLeiosCert :: proxy p -> ValidateView p -> Bool
defaultGetContainsLeiosCert _proxy _view = False

-- | 'getCertifiableLeiosAnnouncement' for a protocol whose headers never carry
-- an announcement.
defaultGetCertifiableLeiosAnnouncement :: proxy p -> ChainDepState p -> Maybe LeiosAnnouncement
defaultGetCertifiableLeiosAnnouncement _proxy _st = Nothing

-- | 'validateLeiosAnnouncement' for a protocol whose headers never carry an
-- announcement, which is therefore never called.
defaultValidateLeiosAnnouncement ::
  ConsensusConfig p ->
  ValidateView p ->
  SlotNo ->
  Ticked (ChainDepState p) ->
  Except (ValidationErr p) OCINStaleness
defaultValidateLeiosAnnouncement _cfg _view _slot _st = pure FreshOCIN

-- | 'leiosAnnouncementToCertify' for a protocol whose headers never announce, so that
-- no header may certify.
defaultLeiosAnnouncementToCertify ::
  ConsensusConfig p ->
  SlotNo ->
  Ticked (ChainDepState p) ->
  Either NotCertifiable LeiosAnnouncement
defaultLeiosAnnouncementToCertify _cfg _slot _st = Left $ NoCertifiableAnnouncement NothingAnnounced

-- | 'getLeiosKeys' for a protocol that has no Leios.
defaultGetLeiosKeys :: proxy p -> CanBeLeader p -> [LeiosSigningKey]
defaultGetLeiosKeys _proxy _canBeLeader = []

-- | 'getLeiosLedgerView' for a protocol that has no Leios.
defaultGetLeiosLedgerView :: proxy p -> LedgerView p -> Maybe LeiosLedgerView
defaultGetLeiosLedgerView _proxy _view = Nothing
