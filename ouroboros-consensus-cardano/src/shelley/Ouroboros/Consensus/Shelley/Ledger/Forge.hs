{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Ouroboros.Consensus.Shelley.Ledger.Forge
  ( forgeShelleyBlock
  ) where

import Cardano.Ledger.BaseTypes (ProtVer (..))
import Cardano.Ledger.Block (EbReferencesAnnouncement (..))
import qualified Cardano.Ledger.Core as Core (TopTx, Tx)
import qualified Cardano.Ledger.Core as SL
  ( blockBodySize
  , hashBlockBody
  , mkBasicBlockBody
  , ppProtocolVersionL
  , txSeqBlockBodyL
  )
import Cardano.Ledger.Dijkstra.BlockBody (leiosCertBlockBodyL)
import Cardano.Ledger.Hashes (originalBytes, unsafeMakeSafeHash)
import qualified Cardano.Ledger.Shelley.API as SL (Block (..), extractValidatedTx)
import qualified Cardano.Protocol.TPraos.BlockHeader as SL
import Control.Exception
import Data.Foldable (asum)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (isJust)
import Data.Maybe.Strict (StrictMaybe (SJust), maybeToStrictMaybe)
import qualified Data.Sequence.Strict as Seq
import Lens.Micro ((&), (.~), (^.))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Leios.Types
  ( ForgedEndorserBlock (..)
  , encodeEndorserBlockSize
  , endorserBlockHash
  , forgeLeiosEb
  )
import Ouroboros.Consensus.Protocol.Abstract (CanBeLeader)
import Ouroboros.Consensus.Protocol.Ledger.HotKey (HotKey)
import Ouroboros.Consensus.Protocol.Praos.Common (WhenLeios, pureLeiosOnly)
import Ouroboros.Consensus.Shelley.Eras
  ( LeiosEraDict (..)
  , ShelleyBasedEra (getLeiosEraDict)
  )
import Ouroboros.Consensus.Shelley.Ledger.Block
import Ouroboros.Consensus.Shelley.Ledger.Config
  ( shelleyProtocolVersion
  )
import Ouroboros.Consensus.Shelley.Ledger.Integrity
import Ouroboros.Consensus.Shelley.Ledger.Ledger (getPParams, tickedShelleyLedgerState)
import Ouroboros.Consensus.Shelley.Ledger.Mempool
import Ouroboros.Consensus.Shelley.Protocol.Abstract
  ( ProtoCrypto
  , ProtocolHeaderSupportsKES (configSlotsPerKESPeriod)
  , mkHeader
  )

{-------------------------------------------------------------------------------
  Forging
-------------------------------------------------------------------------------}

forgeShelleyBlock ::
  forall m era proto.
  ( ShelleyCompatible proto era
  , Applicative (WhenLeios proto)
  , Foldable (WhenLeios proto)
  , Monad m
  ) =>
  HotKey (ProtoCrypto proto) m ->
  CanBeLeader proto ->
  ForgeBlockArgs (ShelleyBlock proto era) ->
  m (ForgeBlockResult (ShelleyBlock proto era))
forgeShelleyBlock
  hotKey
  cbl
  ForgeBlockArgs{..} =
    do
      hdr <-
        mkHeader @_ @(ProtoCrypto proto)
          (Proxy @era)
          hotKey
          cbl
          fbIsLeader
          fbCurrentSlotNo
          fbCurrentBlockNo
          prevHash
          (SL.hashBlockBody @era body)
          actualBodySize
          protocolVersion
          leiosFields
      let blk = mkShelleyBlock $ SL.Block hdr body
      return
        ForgeBlockResult
          { rankingBlock =
              assert (verifyBlockIntegrity (configSlotsPerKESPeriod $ configConsensus fbConfig) blk) blk
          , endorserBlock = asum forgedEb
          }
   where
    protocolVersion = shelleyProtocolVersion $ configBlock fbConfig

    -- Only a protocol with Leios has a value in 'WhenLeios', so the other
    -- protocols build no endorser block. CIP-0164 does not allow an empty
    -- endorser block. A protocol with Leios on an era without 'LeiosEraDict'
    -- is a bug in how the eras are put together, so we fail loudly.
    forgedEb :: WhenLeios proto (Maybe ForgedEndorserBlock)
    forgedEb =
      pureLeiosOnly @proto $ case getLeiosEraDict (Proxy @era) of
        Just LeiosEraDict ->
          forgeLeiosEb validatedUnder . fmap (originalBytes . extractTx)
            <$> nonEmpty fbEbTxs
        Nothing -> error "forgeShelleyBlock: a protocol with Leios needs an era with a LeiosEraDict"

    -- The mempool validated the transactions against this very state.
    validatedUnder =
      toVersionWord16 . pvMajor $
        getPParams (tickedShelleyLedgerState fbCurrentTickedLedgerState) ^. SL.ppProtocolVersionL

    leiosFields =
      (,) (isJust fbLeiosCert) . maybeToStrictMaybe . fmap (announce . forgedEbBody) <$> forgedEb

    announce eb =
      EbReferencesAnnouncement
        { ebReferencesAnnouncementHash = unsafeMakeSafeHash (endorserBlockHash eb)
        , ebReferencesAnnouncementSize = encodeEndorserBlockSize eb
        }

    -- A certifying block's transactions are the certified endorser block's, so
    -- 'fbTxs' is empty then.
    body = case (fbLeiosCert, getLeiosEraDict (Proxy @era)) of
      (Nothing, _) -> txsBody
      (Just cert, Just LeiosEraDict) -> txsBody & leiosCertBlockBodyL .~ SJust cert
      (Just _, Nothing) -> error "forgeShelleyBlock: a certificate needs an era with a LeiosEraDict"

    txsBody =
      SL.mkBasicBlockBody
        & SL.txSeqBlockBodyL
          .~ Seq.fromList (fmap extractTx fbTxs)

    actualBodySize = SL.blockBodySize protocolVersion body

    extractTx :: Validated (GenTx (ShelleyBlock proto era)) -> Core.Tx Core.TopTx era
    extractTx (ShelleyValidatedTx _txid vtx) = SL.extractValidatedTx vtx

    prevHash :: SL.PrevHash
    prevHash =
      toShelleyPrevHash @proto
        . castHash
        . getTipHash
        $ fbCurrentTickedLedgerState
