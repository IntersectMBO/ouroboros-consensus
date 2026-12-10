{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Endorser blocks of a Shelley-based era: the 'BlockSupportsLeios' instance.
module Ouroboros.Consensus.Shelley.Leios () where

import Cardano.Ledger.Alonzo.Tx (AlonzoEraTx (getTotalExUnits))
import qualified Cardano.Ledger.BaseTypes as SL (strictMaybeToMaybe)
import Cardano.Ledger.Binary
  ( Annotator
  , DecCBOR (decCBOR)
  , DecoderError (..)
  , decodeFullAnnotator
  )
import qualified Cardano.Ledger.Block as Core
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Dijkstra
  ( DijkstraApplyBlock
  , InvalidEndorserBlockReferences (..)
  , applyEndorserBlockNoValidation
  )
import qualified Cardano.Ledger.Dijkstra as Dijkstra (DijkstraApplyBlock (..))
import Cardano.Ledger.Dijkstra.Block.Endorser (EbTransactions (..), EraEndorserBlock (..))
import Cardano.Ledger.Dijkstra.Block.Endorser.ReBuilder
  ( EbReBuilderResult (..)
  , EraEndorserBlockReBuilder (..)
  )
import Cardano.Ledger.Dijkstra.PParams (DijkstraEraPParams)
import Cardano.Ledger.Dijkstra.Rules (EbPredFailure)
import qualified Cardano.Ledger.Dijkstra.Rules as Dijkstra
import Cardano.Ledger.Hashes (EraIndependentTx, SafeHash, extractHash)
import Cardano.Ledger.Plutus.ExUnits (ExUnits (..))
import qualified Cardano.Ledger.Shelley.API as SL
import qualified Cardano.Ledger.Shelley.LedgerState as SL
import qualified Cardano.Ledger.State as SL
import Cardano.Protocol.Crypto (StandardCrypto)
import qualified Cardano.Protocol.Leios.BlockHeader as Leios
import qualified Control.Exception as Exception
import qualified Control.State.Transition.Extended as STS
import Data.Bifoldable (bifoldMap)
import qualified Data.ByteString.Lazy as Lazy
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.List.NonEmpty as NE
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import Data.Typeable (Typeable)
import Data.Word (Word32, Word64)
import qualified GHC.IsList as IsList
import GHC.Stack (callStack)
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
import Ouroboros.Consensus.Shelley.Eras (ConwayEraGovDict (..), LeiosEraDict (..))
import Ouroboros.Consensus.Shelley.Ledger.Block
import Ouroboros.Consensus.Shelley.Ledger.Ledger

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

  applyEndorserBlock evs cfg readTables serialised st =
    case getLeiosEraDict (Proxy @era) of
      Nothing -> pure $ Left NotSupportedApplyEndorserBlock
      Just LeiosEraDict -> applyEraEndorserBlock evs cfg readTables serialised st

  -- Blocks before Conway total 'mempty', as we only gather this throughput from
  -- Conway onwards.
  blockTxsTotals ShelleyBlock{shelleyBlockRaw = SL.Block _ blockBody} =
    case getConwayEraGovDict (Proxy @era) of
      Nothing -> mempty
      Just ConwayEraGovDict -> txsTotals (blockBody ^. Core.txSeqBlockBodyL)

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

  -- Only an era with a 'LeiosEraDict' has endorser blocks.
  inlineEndorserBlockTxs serialised blk =
    case getLeiosEraDict (Proxy @era) of
      Nothing -> Left $ DecoderErrorCustom "EndorserBlock" "an era without Leios"
      Just LeiosEraDict -> inlineEraEndorserBlockTxs serialised blk

  -- Only an era with a 'LeiosEraDict' has endorser blocks. A block that
  -- certifies nothing comes back as it is, with no changes.
  applyInlinedEndorserBlockTxs evs cfg readTables blk st =
    case (blockLeiosCert blk, getLeiosEraDict (Proxy @era)) of
      (Nothing, _) -> pure $ Right (pureLedgerResult (st `withLedgerTables` emptyLedgerTables), blk)
      (Just _, Nothing) -> pure $ Left NotSupportedApplyEndorserBlock
      (Just _, Just LeiosEraDict) -> Right <$> applyEraInlinedEndorserBlockTxs evs cfg readTables blk st

-- | 'inlineEndorserBlockTxs' in an era with endorser blocks.
inlineEraEndorserBlockTxs ::
  ( ShelleyCompatible proto era
  , DecCBOR (Annotator (Core.Tx Core.TopTx era))
  ) =>
  SerialisedEndorserBlock ->
  ShelleyBlock proto era ->
  Either DecoderError (ShelleyBlock proto era)
inlineEraEndorserBlockTxs (MkSerialisedEndorserBlock _ txsBytes) blk = do
  txs <- decodeEbTxs txsBytes
  pure
    blk
      { shelleyBlockRaw =
          SL.Block hdr (body & Core.txSeqBlockBodyL .~ StrictSeq.fromList txs)
      }
 where
  SL.Block hdr body = shelleyBlockRaw blk

-- | Decode the transactions of an endorser block, in an era with endorser
-- blocks.
decodeEbTxs ::
  forall era.
  (Core.Era era, DecCBOR (Annotator (Core.Tx Core.TopTx era))) =>
  [LeiosTx] ->
  Either DecoderError [Core.Tx Core.TopTx era]
decodeEbTxs = traverse $ \(MkLeiosTx bytes) ->
  decodeFullAnnotator (Core.eraProtVerLow @era) "Tx" decCBOR (Lazy.fromStrict bytes)

-- | Decode an endorser block of an era with endorser blocks.
decodeEndorserBlock ::
  forall era.
  (EraEndorserBlock era, DecCBOR (Annotator (Core.Tx Core.TopTx era))) =>
  SerialisedEndorserBlock ->
  Either DecoderError (EndorserBlock era)
decodeEndorserBlock (MkSerialisedEndorserBlock (Serialised ebBytes) txsBytes) = do
  references <- decodeFullAnnotator (Core.eraProtVerLow @era) "EndorserBlock" decCBOR ebBytes
  txs <- decodeEbTxs txsBytes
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
  ) =>
  ComputeLedgerEvents ->
  LedgerConfig (ShelleyBlock proto era) ->
  ReadLedgerTables m (ShelleyBlock proto era) ->
  SerialisedEndorserBlock ->
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  m
    ( Either
        ApplyEndorserBlockError
        ( LedgerResult (ShelleyBlock proto era) (LedgerState (ShelleyBlock proto era) DiffMK)
        , TxsTotals
        )
    )
applyEraEndorserBlock evs cfg readTables serialised st =
  case decodeEndorserBlock serialised of
    Left err -> pure . Left $ UndecodableEndorserBlock err
    Right eb -> do
      applied <- applyEraDecodedEndorserBlock applyLedger readTables eb st
      let txs = StrictSeq.fromList $ transactionsOf eb
      pure $ Right (applied, txsTotals txs)
 where
  -- Without events, call the ledger's 'applyEndorserBlockNoValidation'.
  -- That function throws its events away, so with events, do the same work
  -- here: apply the transactions without validating them, keep the events,
  -- and check the references.
  applyLedger nes eb = case evs of
    OmitLedgerEvents ->
      ( applyEndorserBlockNoValidation @(Leios.Header StandardCrypto)
          (shelleyLedgerGlobals cfg)
          nes
          eb
      , []
      )
    ComputeLedgerEvents ->
      let (nes', events) = applyEbTxsUnchecked evs (shelleyLedgerGlobals cfg) nes eb
       in case invalidReferences nes eb of
            Nothing -> (nes', events)
            Just failures -> Exception.throw $ InvalidEndorserBlockReferences failures callStack

  -- The checks of the ledger's 'applyEndorserBlockNoValidation', copied from it,
  -- which the @EB@ rule skips without validation. Keep them in step with it.
  --
  -- TODO: drop this copy once the ledger has a version of
  -- 'applyEndorserBlockNoValidation' that returns the events.
  invalidReferences nes eb =
    let refs = eb ^. referencesEndorserBlockL
     in case SL.strictMaybeToMaybe (nes ^. SL.nesEsL . SL.esLStateL . SL.lsLastEbAnnouncementL) of
          Nothing ->
            Just $
              Dijkstra.EbWasNotAnnouncedInEB (Dijkstra.EbWasNotAnnounced $ Core.hashAnnotated refs) NE.:| []
          Just announcement ->
            -- The failures, if any. This is 'failureToMaybe' from
            -- validation-selective, which this package does not depend on.
            bifoldMap Just (const Nothing) $
              Dijkstra.validateEbReferences
                (nes ^. SL.nesEsL . SL.curPParamsEpochStateL)
                announcement
                refs

-- | The totals of some transactions.
txsTotals ::
  AlonzoEraTx era =>
  StrictSeq.StrictSeq (Core.Tx Core.TopTx era) ->
  TxsTotals
txsTotals txs =
  MkTxsTotals
    { totalTxs = fromIntegral $ length txs
    , totalTxBytes = sum $ txBytes <$> txs
    , totalTxExUnitsMem = fromIntegral mem
    , totalTxExUnitsSteps = fromIntegral steps
    }
 where
  ExUnits mem steps = foldMap getTotalExUnits txs

txBytes :: Core.EraTx era => Core.Tx Core.TopTx era -> Word64
txBytes tx = fromIntegral (tx ^. Core.sizeTxF)

-- | 'applyInlinedEndorserBlockTxs' in an era with endorser blocks, for a block
-- that certifies one.
--
-- The endorser block is built from the transactions in the block's body, with
-- no references: without validation, the @EB@ rule uses the references only to
-- check them against the announcement, and node-to-client skips that check.
applyEraInlinedEndorserBlockTxs ::
  forall m proto era.
  ( Monad m
  , ShelleyCompatible proto era
  , DijkstraApplyBlock (Leios.Header StandardCrypto) era
  ) =>
  ComputeLedgerEvents ->
  LedgerConfig (ShelleyBlock proto era) ->
  ReadLedgerTables m (ShelleyBlock proto era) ->
  ShelleyBlock proto era ->
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  m
    ( LedgerResult (ShelleyBlock proto era) (LedgerState (ShelleyBlock proto era) DiffMK)
    , ShelleyBlock proto era
    )
applyEraInlinedEndorserBlockTxs evs cfg readTables blk st =
  (,bare) <$> applyEraDecodedEndorserBlock applyLedger readTables eb st
 where
  SL.Block hdr body = shelleyBlockRaw blk

  eb =
    mkBasicEndorserBlock
      & transactionsEndorserBlockL .~ EbTransactions (body ^. Core.txSeqBlockBodyL)

  -- The block as it is on chain: a block that certifies has no transactions.
  bare = blk{shelleyBlockRaw = SL.Block hdr (body & Core.txSeqBlockBodyL .~ StrictSeq.empty)}

  applyLedger = applyEbTxsUnchecked evs (shelleyLedgerGlobals cfg)

-- | Apply an endorser block's transactions without validating them, and
-- without checking its references. The node checks the references after this;
-- node-to-client clients don't.
applyEbTxsUnchecked ::
  forall era.
  DijkstraApplyBlock (Leios.Header StandardCrypto) era =>
  ComputeLedgerEvents ->
  SL.Globals ->
  SL.NewEpochState era ->
  EndorserBlock era ->
  (SL.NewEpochState era, [STS.Event (Core.EraRule "EB" era)])
applyEbTxsUnchecked evs globals nes eb = case evs of
  OmitLedgerEvents ->
    let (nes', _failures, _events) =
          Dijkstra.applyEndorserBlock @(Leios.Header StandardCrypto)
            STS.EPDiscard
            STS.ValidateNone
            globals
            nes
            eb
     in (nes', [])
  ComputeLedgerEvents ->
    let (nes', _failures, events) =
          Dijkstra.applyEndorserBlock @(Leios.Header StandardCrypto)
            STS.EPReturn
            STS.ValidateNone
            globals
            nes
            eb
     in (nes', events)

-- | Apply a decoded endorser block with the given ledger function, reading the
-- values its transactions need.
applyEraDecodedEndorserBlock ::
  forall m proto era.
  (Monad m, ShelleyCompatible proto era, EraEndorserBlock era) =>
  ( SL.NewEpochState era ->
    EndorserBlock era ->
    (SL.NewEpochState era, [STS.Event (Core.EraRule "EB" era)])
  ) ->
  ReadLedgerTables m (ShelleyBlock proto era) ->
  EndorserBlock era ->
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  m (LedgerResult (ShelleyBlock proto era) (LedgerState (ShelleyBlock proto era) DiffMK))
applyEraDecodedEndorserBlock applyLedger readTables eb st = do
  values <- readTables $ endorserBlockKeys eb
  let before = st `withLedgerTables` values
      stowed = stowLedgerTables before
      (newEpochState, events) = applyLedger (shelleyLedgerState stowed) eb
      after = stowed{shelleyLedgerState = newEpochState}
  pure
    LedgerResult
      { lrEvents = map ShelleyLedgerEventEB events
      , lrResult = trackingToDiffs $ calculateDifference before $ unstowLedgerTables after
      }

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

referencesOf :: EraEndorserBlock era => EndorserBlock era -> [(SafeHash EraIndependentTx, Word32)]
referencesOf eb = IsList.toList (eb ^. referencesEndorserBlockL . txRefsEbReferencesG)

transactionsOf :: EraEndorserBlock era => EndorserBlock era -> [Core.Tx Core.TopTx era]
transactionsOf eb = toList (unEbTransactions (eb ^. transactionsEndorserBlockL))

-- | A transaction of an endorser block does not apply.
data EndorsedTxInvalid era
  = EndorsedTxInvalid !Int !(EbReBuilderTxError era)

deriving instance Eq (EbReBuilderTxError era) => Eq (EndorsedTxInvalid era)
deriving instance Show (EbReBuilderTxError era) => Show (EndorsedTxInvalid era)
