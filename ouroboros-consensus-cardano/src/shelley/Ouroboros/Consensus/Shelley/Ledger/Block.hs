{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Ouroboros.Consensus.Shelley.Ledger.Block
  ( GetHeader (..)
  , Header (..)
  , IsShelleyBlock
  , ShelleyPerasCertCompatibleWithLedger (..)
  , LedgerPerasCertError
  , NestedCtxt_ (..)
  , ShelleyBasedEra
  , ShelleyBlock (..)
  , ShelleyBlockLedgerEra
  , ShelleyHash (..)

    -- * Shelley Compatibility
  , ShelleyCompatible (..)
  , bodyLeiosCert
  , mkShelleyBlock
  , mkShelleyHeader

    -- * Serialisation
  , decodeShelleyBlock
  , decodeShelleyHeader
  , encodeShelleyBlock
  , encodeShelleyHeader
  , shelleyBinaryBlockInfo

    -- * Conversion
  , fromShelleyPrevHash
  , toShelleyPrevHash
  ) where

import qualified Cardano.Crypto.Hash as Crypto
import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Ledger.Binary
  ( Annotator (..)
  , DecCBOR (..)
  , EncCBOR (..)
  , FullByteString (..)
  , serialize
  )
import qualified Cardano.Ledger.Binary.Plain as Plain
import qualified Cardano.Ledger.Block as SL (EraBlockHeader)
import Cardano.Ledger.Core as SL
  ( eraDecoder
  , eraProtVerLow
  , toEraCBOR
  )
import qualified Cardano.Ledger.Core as SL
  ( BlockBody
  , TranslationContext
  , hashBlockBody
  , txSeqBlockBodyL
  )
import Cardano.Ledger.Dijkstra.BlockBody (leiosCertBlockBodyL)
import Cardano.Ledger.Hashes (HASH)
import qualified Cardano.Ledger.Shelley.API as SL
import Cardano.Protocol.Crypto (Crypto)
import qualified Cardano.Protocol.TPraos.BlockHeader as SL
import qualified Data.ByteString.Lazy as Lazy
import Data.Coerce (coerce)
import Data.Maybe.Strict (StrictMaybe (..), isSJust)
import Data.Typeable (Typeable)
import GHC.Generics (Generic)
import Lens.Micro ((^.))
import NoThunks.Class (NoThunks (..))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.HardFork.Combinator
  ( HasPartialConsensusConfig
  )
import Ouroboros.Consensus.HardFork.History (EpochToPerasRoundInfo)
import Ouroboros.Consensus.HeaderValidation
import Ouroboros.Consensus.Peras.Context
  ( MaybeEraIndexedEpochToPerasRoundInfo
  , StateSupportsPerasEpochContext
  )
import Ouroboros.Consensus.Protocol.Abstract
import Ouroboros.Consensus.Protocol.Praos.Common
  ( PraosTiebreakerView
  , WhenLeios
  )
import Ouroboros.Consensus.Protocol.Signed (SignedHeader)
import Ouroboros.Consensus.Shelley.Eras
import Ouroboros.Consensus.Shelley.Protocol.Abstract
  ( ProtoCrypto
  , ProtocolHeaderSupportsEnvelope (pHeaderPrevHash)
  , ProtocolHeaderSupportsProtocol (CannotForgeError)
  , ShelleyHash (ShelleyHash, unShelleyHash)
  , ShelleyProtocol
  , ShelleyProtocolHeader
  , pHeaderBlock
  , pHeaderBodyHash
  , pHeaderContainsLeiosCert
  , pHeaderHash
  , pHeaderSlot
  )
import Ouroboros.Consensus.Storage.Common (BinaryBlockInfo (..))
import Ouroboros.Consensus.Storage.Serialisation
  ( DecodeDisk
  , EncodeDisk
  )
import Ouroboros.Consensus.Util (ShowProxy (..), hashFromBytesShortE)
import Ouroboros.Consensus.Util.Condense

{-------------------------------------------------------------------------------
  ShelleyCompatible
-------------------------------------------------------------------------------}

type instance BlockProtocol (ShelleyBlock proto era) = proto

class
  ( ShelleyBasedEra era
  , ShelleyProtocol proto
  , -- Header constraints
    Eq (ShelleyProtocolHeader proto)
  , Show (ShelleyProtocolHeader proto)
  , NoThunks (ShelleyProtocolHeader proto)
  , EncCBOR (ShelleyProtocolHeader proto)
  , DecCBOR (Annotator (ShelleyProtocolHeader proto))
  , SL.EraBlockHeader (ShelleyProtocolHeader proto) era
  , SL.ApplyBlock (ShelleyProtocolHeader proto) era
  , Show (CannotForgeError proto)
  , Show (SL.TranslationContext era)
  , -- Block constraints
    EncCBOR (SL.Block (ShelleyProtocolHeader proto) era)
  , DecCBOR (Annotator (SL.Block (ShelleyProtocolHeader proto) era))
  , -- Currently the chain select view is identical
    -- Era and proto crypto must coincide
    TiebreakerView proto ~ PraosTiebreakerView (ProtoCrypto proto)
  , -- Need to be able to sign the protocol header
    SignedHeader (ShelleyProtocolHeader proto)
  , -- ChainDepState needs to be serialisable
    DecodeDisk (ShelleyBlock proto era) (ChainDepState proto)
  , EncodeDisk (ShelleyBlock proto era) (ChainDepState proto)
  , -- Hard-fork related constraints
    HasPartialConsensusConfig proto
  , DecCBOR (SL.PState era)
  , Crypto (ProtoCrypto proto)
  , -- Peras constraints
    StateSupportsPerasEpochContext (ShelleyBlock proto era)
  , BlockSupportsPeras (ShelleyBlock proto era)
  , -- Peras certificates need to be serialisable for the PerasCertDB. The
    -- 'SerialiseDiskConstraints (ShelleyBlock proto era)' instance cannot
    -- discharge this itself: 'PerasCert' is defined per concrete era, so
    -- 'PerasCert (ShelleyBlock proto era)' is stuck for a polymorphic @era@
    -- and matches neither the 'VoidPerasCert' nor the 'V1.PerasCert' instance.
    -- Each concrete era's 'ShelleyCompatible' instance discharges it instead.
    EncodeDisk (ShelleyBlock proto era) (PerasCert (ShelleyBlock proto era))
  , DecodeDisk (ShelleyBlock proto era) (PerasCert (ShelleyBlock proto era))
  , MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock proto era) ~ EpochToPerasRoundInfo
  , ShelleyPerasCertCompatibleWithLedger proto era
  ) =>
  ShelleyCompatible proto era
  where
  -- | The era's 'LeiosEraDict', if the protocol has Leios.
  --
  -- A protocol with Leios can have an instance only for an era that has a
  -- 'LeiosEraDict', so code that has Leios also has the era's Leios fields.
  protocolLeiosEraDict :: WhenLeios proto (LeiosEraDict era)

instance ConvertRawHash (ShelleyBlock proto era) where
  -- 'HASH' is currently 'Blake2b_256', whose digest is 256 bits, i.e. 32 bytes,
  -- so this resolves to 32.
  type HashSize (ShelleyBlock proto era) = Crypto.HashSize HASH
  toShortRawHash _ = Crypto.hashToBytesShort . unShelleyHash
  unsafeFromShortRawHash _ = ShelleyHash . hashFromBytesShortE

{-------------------------------------------------------------------------------
  Shelley blocks and headers
-------------------------------------------------------------------------------}

-- | Shelley-based block type.
--
-- This block is parametrised over both the (ledger) era and the protocol.
data ShelleyBlock proto era = ShelleyBlock
  { shelleyBlockRaw :: !(SL.Block (ShelleyProtocolHeader proto) era)
  , shelleyBlockHeaderHash :: !ShelleyHash
  }

deriving instance ShelleyCompatible proto era => Show (ShelleyBlock proto era)
deriving instance ShelleyCompatible proto era => Eq (ShelleyBlock proto era)

instance
  (Typeable era, Typeable proto) =>
  ShowProxy (ShelleyBlock proto era)

type instance HeaderHash (ShelleyBlock proto era) = ShelleyHash

mkShelleyBlock ::
  ShelleyCompatible proto era =>
  SL.Block (ShelleyProtocolHeader proto) era ->
  ShelleyBlock proto era
mkShelleyBlock raw =
  ShelleyBlock
    { shelleyBlockRaw = raw
    , shelleyBlockHeaderHash = pHeaderHash $ SL.blockHeader raw
    }

class
  ( ShelleyCompatible (BlockProtocol blk) (ShelleyBlockLedgerEra blk)
  , blk ~ ShelleyBlock (BlockProtocol blk) (ShelleyBlockLedgerEra blk)
  ) =>
  IsShelleyBlock blk

instance
  ( proto ~ BlockProtocol (ShelleyBlock proto era)
  , ShelleyCompatible proto era
  ) =>
  IsShelleyBlock (ShelleyBlock proto era)

type family ShelleyBlockLedgerEra blk where
  ShelleyBlockLedgerEra (ShelleyBlock proto era) = era

data instance Header (ShelleyBlock proto era) = ShelleyHeader
  { shelleyHeaderRaw :: !(ShelleyProtocolHeader proto)
  , shelleyHeaderHash :: !ShelleyHash
  }
  deriving Generic

deriving instance ShelleyCompatible proto era => Show (Header (ShelleyBlock proto era))
deriving instance ShelleyCompatible proto era => Eq (Header (ShelleyBlock proto era))
deriving instance ShelleyCompatible proto era => NoThunks (Header (ShelleyBlock proto era))

instance
  (Typeable era, Typeable proto) =>
  ShowProxy (Header (ShelleyBlock proto era))

instance ShelleyCompatible proto era => GetHeader (ShelleyBlock proto era) where
  getHeader (ShelleyBlock rawBlk hdrHash) =
    ShelleyHeader
      { shelleyHeaderRaw = SL.blockHeader rawBlk
      , shelleyHeaderHash = hdrHash
      }

  blockMatchesHeader hdr blk =
    -- Compute the hash the body of the block (the transactions) and compare
    -- that against the hash of the body stored in the header.
    SL.hashBlockBody blockBody == pHeaderBodyHash shelleyHdr
      -- The body hash does not cover this claim, so it is checked separately.
      && bodyContainsCert == pHeaderContainsLeiosCert shelleyHdr
      -- A CertRB carries a certificate instead of transactions, never both.
      && not (bodyContainsCert && bodyContainsTxs)
   where
    ShelleyHeader{shelleyHeaderRaw = shelleyHdr} = hdr
    ShelleyBlock{shelleyBlockRaw = SL.Block _ blockBody} = blk
    bodyContainsCert = isSJust (bodyLeiosCert blockBody)
    bodyContainsTxs = not (null (blockBody ^. SL.txSeqBlockBodyL))

  headerIsEBB = const Nothing

-- | The Leios certificate of a block body. Only an era with a 'LeiosEraDict'
-- has a certificate field.
bodyLeiosCert :: forall era. ShelleyBasedEra era => SL.BlockBody era -> StrictMaybe LeiosCert
bodyLeiosCert blockBody = case getLeiosEraDict (Proxy @era) of
  Just LeiosEraDict -> blockBody ^. leiosCertBlockBodyL
  Nothing -> SNothing

mkShelleyHeader ::
  ShelleyCompatible proto era =>
  ShelleyProtocolHeader proto ->
  Header (ShelleyBlock proto era)
mkShelleyHeader raw =
  ShelleyHeader
    { shelleyHeaderRaw = raw
    , shelleyHeaderHash = pHeaderHash raw
    }

instance ShelleyCompatible proto era => HasHeader (ShelleyBlock proto era) where
  getHeaderFields = getBlockHeaderFields

instance ShelleyCompatible proto era => HasHeader (Header (ShelleyBlock proto era)) where
  getHeaderFields hdr =
    HeaderFields
      { headerFieldHash = pHeaderHash . shelleyHeaderRaw $ hdr
      , headerFieldSlot = pHeaderSlot . shelleyHeaderRaw $ hdr
      , headerFieldBlockNo = coerce . pHeaderBlock . shelleyHeaderRaw $ hdr
      }

instance ShelleyCompatible proto era => GetPrevHash (ShelleyBlock proto era) where
  headerPrevHash =
    fromShelleyPrevHash
      . pHeaderPrevHash
      . shelleyHeaderRaw

instance StandardHash (ShelleyBlock proto era)

instance ShelleyCompatible proto era => HasAnnTip (ShelleyBlock proto era)

-- The 'ValidateEnvelope' instance lives in the
-- "Ouroboros.Consensus.Shelley.Ledger.Ledger" module because of the
-- dependency on the 'LedgerConfig'.

{-------------------------------------------------------------------------------
  Conversion between Peras certificates type between Ledger and Consensus
-------------------------------------------------------------------------------}

-- | Error type for Ledger <=> Consensus Peras certificate conversions.
--
-- NOTE: this will disappear once we have a proper type for Peras certificates
-- in the Ledger.
type LedgerPerasCertError = String

-- | Bridge between the Peras certificates types between Consensus and Ledger
--
-- NOTE: this will disappear once we have a proper type for Peras certificates
-- in the Ledger.
class ShelleyPerasCertCompatibleWithLedger proto era where
  -- | Extract a Peras certificate from a Shelley block body, if present
  extractPerasCertFromShelleyBlockBody ::
    SL.BlockBody era ->
    Either LedgerPerasCertError (Maybe (PerasCert (ShelleyBlock proto era)))

  -- | Inject a Peras certificate into a Shelley block body
  injectPerasCertIntoShelleyBlockBody ::
    PerasCert (ShelleyBlock proto era) ->
    SL.BlockBody era ->
    SL.BlockBody era

{-------------------------------------------------------------------------------
  Conversions
-------------------------------------------------------------------------------}

-- | From @cardano-ledger-specs@ to @ouroboros-consensus@
fromShelleyPrevHash ::
  SL.PrevHash -> ChainHash (ShelleyBlock proto era)
fromShelleyPrevHash SL.GenesisHash = GenesisHash
fromShelleyPrevHash (SL.BlockHash h) = BlockHash (ShelleyHash $ SL.unHashHeader h)

-- | From @ouroboros-consensus@ to @cardano-ledger-specs@
toShelleyPrevHash ::
  ChainHash (Header (ShelleyBlock proto era)) -> SL.PrevHash
toShelleyPrevHash GenesisHash = SL.GenesisHash
toShelleyPrevHash (BlockHash (ShelleyHash h)) = SL.BlockHash $ SL.HashHeader h

{-------------------------------------------------------------------------------
  NestedCtxt
-------------------------------------------------------------------------------}

data instance NestedCtxt_ (ShelleyBlock proto era) f a where
  CtxtShelley :: NestedCtxt_ (ShelleyBlock proto era) f (f (ShelleyBlock proto era))

deriving instance Show (NestedCtxt_ (ShelleyBlock proto era) f a)

instance TrivialDependency (NestedCtxt_ (ShelleyBlock proto era) f) where
  type TrivialIndex (NestedCtxt_ (ShelleyBlock proto era) f) = f (ShelleyBlock proto era)
  hasSingleIndex CtxtShelley CtxtShelley = Refl
  indexIsTrivial = CtxtShelley

instance SameDepIndex (NestedCtxt_ (ShelleyBlock proto era) f)
instance HasNestedContent f (ShelleyBlock proto era)

{-------------------------------------------------------------------------------
  Serialisation
-------------------------------------------------------------------------------}

instance ShelleyCompatible proto era => EncCBOR (ShelleyBlock proto era) where
  -- Don't encode the header hash, we recompute it during deserialisation
  encCBOR = encCBOR . shelleyBlockRaw

instance ShelleyCompatible proto era => DecCBOR (Annotator (ShelleyBlock proto era)) where
  decCBOR = fmap mkShelleyBlock <$> decCBOR

instance ShelleyCompatible proto era => EncCBOR (Header (ShelleyBlock proto era)) where
  -- Don't encode the header hash, we recompute it during deserialisation
  encCBOR = encCBOR . shelleyHeaderRaw

instance ShelleyCompatible proto era => DecCBOR (Annotator (Header (ShelleyBlock proto era))) where
  decCBOR = fmap mkShelleyHeader <$> decCBOR

encodeShelleyBlock ::
  forall proto era.
  ShelleyCompatible proto era =>
  ShelleyBlock proto era -> Plain.Encoding
encodeShelleyBlock = toEraCBOR @era

decodeShelleyBlock ::
  forall proto era.
  ShelleyCompatible proto era =>
  forall s.
  Plain.Decoder s (Lazy.ByteString -> Either Plain.DecoderError (ShelleyBlock proto era))
decodeShelleyBlock =
  eraDecoder @era $
    (. Full) . runAnnotator <$> decCBOR

shelleyBinaryBlockInfo ::
  forall proto era. ShelleyCompatible proto era => ShelleyBlock proto era -> BinaryBlockInfo
shelleyBinaryBlockInfo blk =
  BinaryBlockInfo
    { -- Drop the 'encodeListLen' that precedes the header and the body (= tx
      -- seq)
      headerOffset = 1
    , -- The Shelley decoders use annotations, so this is cheap
      headerSize = fromIntegral $ Lazy.length (serialize (SL.eraProtVerLow @era) (getHeader blk))
    }

encodeShelleyHeader ::
  forall proto era.
  ShelleyCompatible proto era =>
  Header (ShelleyBlock proto era) -> Plain.Encoding
encodeShelleyHeader = toEraCBOR @era

-- The `error` call is introduced to work around the change of the type of `runAnnotator`. The annotated decoder has type `Lazy.ByteString -> Either DecoderError (Header (ShelleyBlock proto era))`, but we need `(Lazy.ByteString -> Header (ShelleyBlock proto era))`. We have no way to handle the inner decoder error without actually running the decoder. We also know that the current code does not allow `Header` decoding to fail in a way different than normal CBOR failures. Hence, we chose to introduce an error call here. We intend to refactor `Header` decoding in Consesnus to not have to have this error call.
decodeShelleyHeader ::
  forall proto era.
  ShelleyCompatible proto era =>
  forall s.
  Plain.Decoder s (Lazy.ByteString -> Header (ShelleyBlock proto era))
decodeShelleyHeader =
  eraDecoder @era $
    (. Full)
      . (either (\e -> error ("Impossible, header decoder failed: " <> show e)) id .)
      . runAnnotator
      <$> decCBOR

{-------------------------------------------------------------------------------
  Condense
-------------------------------------------------------------------------------}

instance ShelleyCompatible proto era => Condense (ShelleyBlock proto era) where
  condense = show . shelleyBlockRaw

instance ShelleyCompatible proto era => Condense (Header (ShelleyBlock proto era)) where
  condense = show . shelleyHeaderRaw
