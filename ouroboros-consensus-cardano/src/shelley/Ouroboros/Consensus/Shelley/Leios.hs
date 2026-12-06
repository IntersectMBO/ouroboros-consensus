{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Endorser blocks of a Shelley-based era: the 'BlockSupportsLeios' instance.
module Ouroboros.Consensus.Shelley.Leios () where

import Cardano.Ledger.Alonzo.Tx (AlonzoEraTx (getTotalExUnits))
import Cardano.Ledger.Api (BabbageEraTxBody)
import qualified Cardano.Ledger.BaseTypes as SL (strictMaybeToMaybe)
import Cardano.Ledger.Binary
  ( Annotator
  , DecCBOR (decCBOR)
  , DecoderError
  , decodeFullAnnotator
  )
import qualified Cardano.Ledger.Block as Core
import Cardano.Ledger.Conway.Rules (totalRefScriptSizeInBlock)
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Dijkstra
  ( DijkstraApplyBlock
  , EbBuilderResult (..)
  , EraEndorserBlockBuilder (..)
  , applyEndorserBlockNoValidation
  )
import Cardano.Ledger.Dijkstra.Block.Endorser (EbTransactions (..), EraEndorserBlock (..))
import Cardano.Ledger.Dijkstra.Block.Endorser.ReBuilder
  ( EbReBuilderResult (..)
  , EraEndorserBlockReBuilder (..)
  )
import Cardano.Ledger.Dijkstra.PParams (DijkstraEraPParams)
import Cardano.Ledger.Dijkstra.Rules (EbPredFailure)
import Cardano.Ledger.Hashes (EraIndependentTx, SafeHash, extractHash)
import Cardano.Ledger.Plutus.ExUnits (ExUnits (..))
import qualified Cardano.Ledger.Shelley.API as SL
import qualified Cardano.Ledger.Shelley.LedgerState as SL
import qualified Cardano.Ledger.State as SL
import Cardano.Protocol.Crypto (StandardCrypto)
import qualified Cardano.Protocol.Leios.BlockHeader as Leios
import Control.Monad (forM)
import qualified Data.ByteString.Lazy as Lazy
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import Data.Typeable (Typeable)
import Data.Word (Word32, Word64)
import qualified GHC.IsList as IsList
import Lens.Micro ((&), (.~), (^.))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.SupportsMempool (toVersionWord16)
import Ouroboros.Consensus.Ledger.Tables.Utils
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint (..)
  , LeiosTx (..)
  , Serialised (..)
  , SerialisedEndorserBlock (..)
  )
import Ouroboros.Consensus.Shelley.Eras (LeiosEraDict (..))
import Ouroboros.Consensus.Shelley.Ledger.Block
import Ouroboros.Consensus.Shelley.Ledger.Ledger
import Ouroboros.Consensus.Shelley.Ledger.Mempool (GenTx, Validated (..))
import Ouroboros.Consensus.Util (coerceMapKeys)

instance ShelleyCompatible proto era => BlockSupportsLeios (ShelleyBlock proto era) where
  blockLeiosCert ShelleyBlock{shelleyBlockRaw = SL.Block _ blockBody} =
    SL.strictMaybeToMaybe (bodyLeiosCert blockBody)

  ledgerAnnouncedLeiosPoint st =
    toPoint
      <$> SL.strictMaybeToMaybe
        (shelleyLedgerState st ^. SL.nesEsL . SL.esLStateL . SL.lsLastEbAnnouncementL)
   where
    toPoint SL.EbAnnouncement{SL.ebAnnouncement = ann, SL.ebAnnouncementSlotNo = slot} =
      MkLeiosPoint slot (extractHash (Core.ebReferencesAnnouncementHash ann))

  applyEndorserBlock cfg readTables serialised st =
    case getLeiosEraDict (Proxy @era) of
      Nothing -> pure $ Left NotSupportedApplyEndorserBlock
      Just LeiosEraDict -> applyEraEndorserBlock cfg readTables serialised st

  blockTxsTotals st ShelleyBlock{shelleyBlockRaw = SL.Block _ blockBody} =
    case getLeiosEraDict (Proxy @era) of
      Nothing ->
        MkTxsTotals (fromIntegral $ length txs) (sum $ txBytes <$> txs) 0 0 0
      Just LeiosEraDict ->
        txsTotals (ledgerProtVer st) (shelleyLedgerTables st) txs
   where
    txs = blockBody ^. Core.txSeqBlockBodyL

  validateEndorserBlock cfg readTables lookupTxCache onTxValidated serialised st =
    case getLeiosEraDict (Proxy @era) of
      Nothing ->
        pure $
          MkValidationResult
            (Just NotSupportedValidateEndorserBlock)
            (MkValidationSummary minBound IntMap.empty 0)
      Just LeiosEraDict ->
        validateEraEndorserBlock
          cfg
          readTables
          lookupTxCache
          onTxValidated
          serialised
          st

  buildEndorserBlock cfg onTxTried txs st =
    case getLeiosEraDict (Proxy @era) of
      Nothing -> pure $ MkBuildResult (Just NotSupportedBuildEndorserBlock) []
      Just LeiosEraDict -> buildEraEndorserBlock cfg onTxTried txs st

-- | Decode an endorser block of an era with endorser blocks.
decodeEndorserBlock ::
  forall era.
  (EraEndorserBlock era, DecCBOR (Annotator (Core.Tx Core.TopTx era))) =>
  SerialisedEndorserBlock ->
  Either DecoderError (EndorserBlock era)
decodeEndorserBlock (MkSerialisedEndorserBlock (Serialised ebBytes) txsBytes) = do
  references <- decodeFullAnnotator (Core.eraProtVerLow @era) "EndorserBlock" decCBOR ebBytes
  txs <- forM txsBytes $ \(MkLeiosTx bytes) ->
    decodeFullAnnotator (Core.eraProtVerLow @era) "Tx" decCBOR (Lazy.fromStrict bytes)
  pure $
    mkBasicEndorserBlock
      & referencesEndorserBlockL .~ references
      & transactionsEndorserBlockL .~ EbTransactions (StrictSeq.fromList txs)

-- | The inputs of the transactions of an endorser block it does not produce
-- itself, like 'Core.neededTxInsForBlock'.
--
-- TODO Upstream to the ledger, next to 'Core.neededTxInsForBlock'.
endorserBlockKeys ::
  EraEndorserBlock era => EndorserBlock era -> LedgerTables (ShelleyBlock proto era) KeysMK
endorserBlockKeys eb =
  LedgerTables . KeysMK . Set.mapMonotonic BigEndianTxIn $
    Set.filter (\(SL.TxIn txId _) -> txId `Set.notMember` ownTxIds) allTxIns
 where
  txs = transactionsOf eb
  allTxIns = foldMap (^. Core.bodyTxL . Core.allInputsTxBodyF) txs
  ownTxIds = foldMap (Set.singleton . Core.txIdTx) txs

-- | 'applyEndorserBlock' in an era with endorser blocks.
applyEraEndorserBlock ::
  forall m proto era.
  ( Monad m
  , ShelleyCompatible proto era
  , DecCBOR (Annotator (Core.Tx Core.TopTx era))
  , DijkstraApplyBlock (Leios.Header StandardCrypto) era
  , DijkstraEraPParams era
  , Show (EbPredFailure era)
  , AlonzoEraTx era
  , BabbageEraTxBody era
  ) =>
  LedgerConfig (ShelleyBlock proto era) ->
  ReadLedgerTables m (ShelleyBlock proto era) ->
  SerialisedEndorserBlock ->
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  m (Either ApplyEndorserBlockError (LedgerState (ShelleyBlock proto era) DiffMK, TxsTotals))
applyEraEndorserBlock cfg readTables serialised st =
  case decodeEndorserBlock serialised of
    Left err -> pure . Left $ UndecodableEndorserBlock err
    Right eb -> do
      values <- readTables $ endorserBlockKeys eb
      let txs = StrictSeq.fromList $ transactionsOf eb
      pure . Right $ (apply eb values, txsTotals (ledgerProtVer st) values txs)
 where
  apply eb values =
    let before = st `withLedgerTables` values
        stowed = stowLedgerTables before
        after =
          stowed
            { shelleyLedgerState =
                applyEndorserBlockNoValidation @(Leios.Header StandardCrypto)
                  (shelleyLedgerGlobals cfg)
                  (shelleyLedgerState stowed)
                  eb
            }
     in trackingToDiffs $ calculateDifference before $ unstowLedgerTables after

-- | The totals of transactions applied in a row on the given values, which
-- hold the inputs they do not produce themselves.
txsTotals ::
  (AlonzoEraTx era, BabbageEraTxBody era) =>
  SL.ProtVer ->
  LedgerTables (ShelleyBlock proto era) ValuesMK ->
  StrictSeq.StrictSeq (Core.Tx Core.TopTx era) ->
  TxsTotals
txsTotals pv (LedgerTables (ValuesMK utxo)) txs =
  MkTxsTotals
    { totalTxs = fromIntegral $ length txs
    , totalTxBytes = sum $ txBytes <$> txs
    , totalTxExUnitsMem = fromIntegral mem
    , totalTxExUnitsSteps = fromIntegral steps
    , totalTxRefScriptBytes =
        fromIntegral $ totalRefScriptSizeInBlock pv txs (SL.UTxO $ coerceMapKeys utxo)
    }
 where
  ExUnits mem steps = foldMap getTotalExUnits txs

txBytes :: Core.EraTx era => Core.Tx Core.TopTx era -> Word64
txBytes tx = fromIntegral (tx ^. Core.sizeTxF)

ledgerProtVer ::
  ShelleyCompatible proto era => LedgerState (ShelleyBlock proto era) mk -> SL.ProtVer
ledgerProtVer st = getPParams (shelleyLedgerState st) ^. Core.ppProtocolVersionL

-- | 'validateEndorserBlock' in an era with endorser blocks: re-build it with
-- the ledger's endorser block re-builder on the announcing block's ledger
-- state, reapplying the transactions validated before.
--
-- The re-builder checks what the EB rule will: the announcement (hash, size,
-- slot), each transaction against its reference (hash, size, position), the
-- limits, and that no transaction is missing.
validateEraEndorserBlock ::
  forall m proto era.
  ( Monad m
  , ShelleyCompatible proto era
  , EraEndorserBlockReBuilder era
  , DecCBOR (Annotator (Core.Tx Core.TopTx era))
  ) =>
  LedgerConfig (ShelleyBlock proto era) ->
  ReadLedgerTables m (ShelleyBlock proto era) ->
  LookupTxCache m ->
  OnTxValidated m ->
  SerialisedEndorserBlock ->
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  m ValidationResult
validateEraEndorserBlock cfg readTables lookupTxCache onTxValidated serialised st =
  case decodeEndorserBlock serialised of
    Left err -> pure $ invalid initial err
    Right eb -> do
      -- The ledger state with the inputs of all the transactions, read at once
      -- as for a block.
      --
      -- TODO Read them in batches once the parameters allow endorser blocks
      -- with many more inputs.
      values <- readTables $ endorserBlockKeys eb
      let nes = shelleyLedgerState $ stowLedgerTables (st `withLedgerTables` values)
      case mkInitEbReBuilderState nes (eb ^. referencesEndorserBlockL) of
        Left err -> pure $ invalid initial err
        Right reBuilder -> do
          -- Determine which txs we can just reapply
          let txHashes = map (extractHash . fst) (referencesOf eb)
          validatedBefore <- lookupTxCache protocolVersion txHashes
          go 0 reBuilder initial $
            zip3 txHashes (transactionsOf eb) validatedBefore
 where
  globals = shelleyLedgerGlobals cfg

  -- The endorser block's slot is also its announcer's.
  slot = fromWithOrigin (SlotNo 0) (getTipSlot st)

  protocolVersion =
    toVersionWord16 . SL.pvMajor $
      getPParams (shelleyLedgerState st) ^. Core.ppProtocolVersionL

  initial = MkValidationSummary protocolVersion IntMap.empty 0

  -- With the offset of the next transaction.
  go off reBuilder summary = \case
    [] -> pure $ case finalizeEbReBuilder reBuilder of
      Left err -> invalid summary err
      Right _ -> MkValidationResult Nothing summary
    (txHash, tx, cached) : rest ->
      case snocTxEbReBuilder globals reBuilder (supply reBuilder tx cached) of
        EbReBuilderSuccess reBuilder' _vtx
          | cached ->
              next (Reapplied txHash) reBuilder' summary{summaryReapplied = summaryReapplied summary + 1}
          | otherwise ->
              next
                (Applied txHash)
                reBuilder'
                summary{summaryApplied = IntMap.insert off txHash (summaryApplied summary)}
        EbReBuilderError err _vtx -> pure $ invalid summary err
        EbReBuilderTxError ix err -> pure . invalid summary $ EndorsedTxInvalid ix err
     where
      next info reBuilder' summary' =
        onTxValidated info >>= \case
          StopValidating -> pure $ MkValidationResult (Just ValidationStopped) summary'
          ContinueValidating -> go (off + 1) reBuilder' summary' rest

  -- The tx cache records only that a tx validated, not its 'SL.ValidatedTx'.
  --
  -- TODO The ledger documents 'SL.unsafeMakeValidatedTx' as for testing only;
  -- the re-builder could take the tx as validated before instead.
  supply reBuilder tx cached
    | cached =
        let nes = getEbReBuilderStateNewEpochState reBuilder
         in Left $ SL.unsafeMakeValidatedTx globals (SL.mkMempoolEnv nes slot) (SL.mkMempoolState nes) tx
    | otherwise = Right tx

  invalid :: (Eq e, Show e, Typeable e) => ValidationSummary -> e -> ValidationResult
  invalid summary err = MkValidationResult (Just (InvalidEndorserBlock err)) summary

-- | 'buildEndorserBlock' in an era with endorser blocks, with the ledger's
-- endorser block builder.
buildEraEndorserBlock ::
  forall m proto era.
  ( Monad m
  , ShelleyCompatible proto era
  , EraEndorserBlockBuilder era
  ) =>
  LedgerConfig (ShelleyBlock proto era) ->
  (Validated (GenTx (ShelleyBlock proto era)) -> m WhetherContinue) ->
  [Validated (GenTx (ShelleyBlock proto era))] ->
  TickedLedgerState (ShelleyBlock proto era) ValuesMK ->
  m (BuildResult (ShelleyBlock proto era))
buildEraEndorserBlock cfg onTxTried txs st =
  go (mkInitEbBuilderState (tickedShelleyLedgerState (stowLedgerTables st))) [] txs
 where
  globals = shelleyLedgerGlobals cfg

  go builder added = \case
    [] -> pure $ MkBuildResult Nothing (reverse added)
    tx@(ShelleyValidatedTx _ vtx) : rest ->
      case snocValidatedTxEbBuilder globals builder vtx of
        EbBuilderSuccess builder' -> next tx builder' (tx : added) rest
        EbBuilderTxError _ -> next tx builder added rest
        EbBuilderLimitExceeded _ -> pure $ MkBuildResult Nothing (reverse added)

  next tx builder added rest =
    onTxTried tx >>= \case
      StopValidating -> pure $ MkBuildResult (Just BuildingStopped) (reverse added)
      ContinueValidating -> go builder added rest

referencesOf :: EraEndorserBlock era => EndorserBlock era -> [(SafeHash EraIndependentTx, Word32)]
referencesOf eb = IsList.toList (eb ^. referencesEndorserBlockL . txRefsEbReferencesG)

transactionsOf :: EraEndorserBlock era => EndorserBlock era -> [Core.Tx Core.TopTx era]
transactionsOf eb = toList (unEbTransactions (eb ^. transactionsEndorserBlockL))

-- | A transaction of an endorser block does not apply.
data EndorsedTxInvalid era
  = EndorsedTxInvalid !Int !(EbReBuilderTxError era)

deriving instance Eq (EbReBuilderTxError era) => Eq (EndorsedTxInvalid era)
deriving instance Show (EbReBuilderTxError era) => Show (EndorsedTxInvalid era)
