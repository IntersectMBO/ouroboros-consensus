{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Mocked Peras certificates without crypto.
module Ouroboros.Consensus.Peras.Cert.Mock
  ( MockPerasCert (..)
  ) where

import Cardano.Binary
  ( FromCBOR (..)
  , ToCBOR (..)
  , decodeListLenOf
  , encodeListLen
  )
import Codec.CBOR.Decoding (Decoder)
import Codec.CBOR.Encoding (Encoding)
import Control.DeepSeq (NFData)
import Data.Containers.NonEmpty (NE)
import Data.Data (Proxy (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Measure as Measure
import Data.Set (Set)
import qualified Data.Set.NonEmpty as NESet
import Data.Set.NonEmpty.Internal (NESet (..))
import Data.Typeable (Typeable)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.Block.Abstract
  ( ConvertRawHash
  , Point
  , StandardHash
  , decodeRawHash
  , encodeRawHash
  )
import Ouroboros.Consensus.Ledger.SupportsMempool
  ( ByteSize32
  , HasSizeForBlockBodyInclusion (..)
  , IgnoringOverflow
  )
import Ouroboros.Consensus.Node.Serialisation (SerialiseNodeToNode (..))
import Ouroboros.Consensus.Peras.Cert.Class (IsPerasCert (..))
import Ouroboros.Consensus.Peras.Types
  ( BoostedBlock
  , PerasRoundNo
  , PerasSeatIndex
  )
import Ouroboros.Consensus.Storage.Serialisation
import Ouroboros.Consensus.Util (ShowProxy)
import Ouroboros.Network.Block (decodePoint, encodePoint)
import Ouroboros.Network.Util (ShowProxy (..))

-- | Mocked Peras certificates without crypto.
--
-- NOTE: this is parameterized around the concrete block type being certified.
data MockPerasCert blk
  = MockPerasCert
  { mockCertRound :: !PerasRoundNo
  , mockCertBlock :: !(Point blk)
  , mockCertVoters :: !(NE (Set PerasSeatIndex))
  }

deriving instance StandardHash blk => Show (MockPerasCert blk)
deriving instance StandardHash blk => Eq (MockPerasCert blk)
deriving instance StandardHash blk => Ord (MockPerasCert blk)
deriving instance StandardHash blk => NoThunks (MockPerasCert blk)
deriving instance StandardHash blk => NFData (MockPerasCert blk)
deriving instance Generic (MockPerasCert blk)

type instance BoostedBlock (MockPerasCert blk) = Point blk

instance IsPerasCert (MockPerasCert blk) blk where
  getPerasCertRound = mockCertRound
  getPerasCertBlock = mockCertBlock

instance HasSizeForBlockBodyInclusion (IgnoringOverflow ByteSize32) (MockPerasCert blk) where
  getSizeForBlockBodyInclusion = const Measure.zero

instance ShowProxy blk => ShowProxy (MockPerasCert blk) where
  showProxy _ = "MockPerasCert(" <> showProxy (Proxy @blk) <> ")"

-- | Encode a 'MockPerasCert', parameterised by how to encode the round number
-- and the certified 'Point', which is what varies between the codecs below.
encodeMockPerasCert ::
  (PerasRoundNo -> Encoding) ->
  (Point blk -> Encoding) ->
  MockPerasCert blk ->
  Encoding
encodeMockPerasCert
  encRound
  encPoint
  MockPerasCert
    { mockCertRound
    , mockCertBlock
    , mockCertVoters
    } =
    encodeListLen 3
      <> encRound mockCertRound
      <> encPoint mockCertBlock
      <> toCBOR (NonEmpty.toList (NESet.toList mockCertVoters))

-- | Decode a 'MockPerasCert', parameterised by how to decode the round number
-- and the certified 'Point'. Inverse of 'encodeMockPerasCert'.
decodeMockPerasCert ::
  Decoder s PerasRoundNo ->
  Decoder s (Point blk) ->
  Decoder s (MockPerasCert blk)
decodeMockPerasCert decRound decPoint = do
  decodeListLenOf 3
  mockCertRound <- decRound
  mockCertBlock <- decPoint
  xs <- fromCBOR
  mockCertVoters <- case NonEmpty.nonEmpty xs of
    Nothing -> fail "Expected a non-empty set of PerasSeatIndex"
    Just neSet -> pure (NESet.fromList neSet)
  pure
    MockPerasCert
      { mockCertRound
      , mockCertBlock
      , mockCertVoters
      }

encodeRawPoint :: forall blk. ConvertRawHash blk => Point blk -> Encoding
encodeRawPoint = encodePoint (encodeRawHash (Proxy @blk))

decodeRawPoint :: forall blk s. ConvertRawHash blk => Decoder s (Point blk)
decodeRawPoint = decodePoint (decodeRawHash (Proxy @blk))

instance (Typeable blk, FromCBOR (Point blk)) => FromCBOR (MockPerasCert blk) where
  fromCBOR = decodeMockPerasCert fromCBOR fromCBOR

instance (Typeable blk, ToCBOR (Point blk)) => ToCBOR (MockPerasCert blk) where
  toCBOR = encodeMockPerasCert toCBOR toCBOR

instance ConvertRawHash blk => SerialiseNodeToNode blk (MockPerasCert blk) where
  encodeNodeToNode ccfg version =
    encodeMockPerasCert (encodeNodeToNode ccfg version) (encodeNodeToNode ccfg version)
  decodeNodeToNode ccfg version =
    decodeMockPerasCert (decodeNodeToNode ccfg version) (decodeNodeToNode ccfg version)

instance ConvertRawHash blk => EncodeDisk blk (MockPerasCert blk) where
  encodeDisk _ = encodeMockPerasCert toCBOR encodeRawPoint

instance ConvertRawHash blk => DecodeDisk blk (MockPerasCert blk) where
  decodeDisk _ = decodeMockPerasCert fromCBOR decodeRawPoint

-- * Orphan instances

-- NOTE: we need this to be able to derive a couple of other classes for
-- 'NESet PerasSeatIndex'.
deriving instance Generic (NESet a)
