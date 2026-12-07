{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeApplications #-}

-- | A forged Dijkstra block announces the endorser block that 'forgeBlock'
-- returns.
module Test.Consensus.Shelley.Forge (tests) where

import qualified Cardano.Crypto.Hash as Hash
import qualified Cardano.Ledger.Alonzo.Rules as Alonzo (AlonzoUtxoEvent (..), AlonzoUtxowEvent (..))
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import qualified Cardano.Ledger.BaseTypes as SL (Globals (..), ProtVer (..))
import Cardano.Ledger.Block (EbReferencesAnnouncement (..))
import qualified Cardano.Ledger.Block as Ledger (Block (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Core (bodyTxL, feeTxBodyL, hashBlockBody, outputsTxBodyL, ppProtocolVersionL)
import Cardano.Ledger.Dijkstra (DijkstraEra, InvalidEndorserBlockReferences (..))
import Cardano.Ledger.Dijkstra.PParams (ppMaxEndorserBlockReferencesSizeL)
import qualified Cardano.Ledger.Dijkstra.Rules as Dijkstra
  ( DijkstraLedgerEvent (..)
  , EbPredFailure (..)
  )
import Cardano.Ledger.Hashes
  ( EraIndependentTxBody
  , HASH
  , SafeHash
  , extractHash
  , originalBytes
  , unsafeMakeSafeHash
  )
import Cardano.Ledger.MemoBytes (getMemoRawType)
import Cardano.Ledger.MempoolTx (unwrapMempoolTx)
import qualified Cardano.Ledger.Shelley.API as SL
  ( mkMempoolEnv
  , mkMempoolState
  , unsafeMakeValidatedTx
  )
import Cardano.Ledger.Shelley.LedgerState
  ( curPParamsEpochStateL
  , esLStateL
  , lsLastEbAnnouncementL
  , nesEsL
  )
import qualified Cardano.Ledger.Shelley.Rules as Shelley (ShelleyUtxowEvent (..))
import Cardano.Ledger.State (EbAnnouncement (..))
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import qualified Cardano.Protocol.Leios.BlockHeader as Leios
import qualified Cardano.Protocol.TPraos.OCert as SL (KESPeriod (..))
import Cardano.Slotting.EpochInfo (fixedEpochInfo)
import Control.Exception (evaluate, try)
import Control.Tracer (nullTracer)
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Sequence.Strict as StrictSeq
import Lens.Micro ((%~), (&), (.~), (^.))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime (slotLengthFromSec)
import Ouroboros.Consensus.Config
  ( SecurityParam (..)
  , TopLevelConfig (..)
  , emptyCheckpointsMap
  )
import Ouroboros.Consensus.Ledger.Basics (ComputeLedgerEvents (..), LedgerResult (..))
import Ouroboros.Consensus.Ledger.Tables
  ( CanStowLedgerTables (..)
  , HasLedgerTables (..)
  , LedgerTables (..)
  , ReadLedgerTables
  )
import qualified Ouroboros.Consensus.Ledger.Tables as Tables (TxIn, TxOut)
import Ouroboros.Consensus.Ledger.Tables.MapKind (DiffMK, EmptyMK, ValuesMK (..))
import Ouroboros.Consensus.Ledger.Tables.Utils (applyDiffs, forgetLedgerTables)
import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , ForgedEndorserBlock
  , LeiosPoint (..)
  , LeiosTx (..)
  , SerialisedEndorserBlock (..)
  , TxHash
  , encodeEndorserBlockSize
  , endorserBlockHash
  , endorserBlockReferences
  , forgedEbBody
  , forgedEbTxs
  , serialiseEndorserBlock
  )
import Ouroboros.Consensus.Protocol.Praos
  ( ConsensusConfig (..)
  , PraosIsLeader (..)
  , PraosParams (..)
  )
import Ouroboros.Consensus.Protocol.Praos.Common
  ( MaxMajorProtVer (..)
  , PraosCanBeLeader (..)
  , instantiatePraosCredentials
  )
import Ouroboros.Consensus.Protocol.Praos2 (ConsensusConfig (..))
import Ouroboros.Consensus.Shelley.Eras (StandardCrypto)
import Ouroboros.Consensus.Shelley.HFEras (StandardDijkstraBlock)
import Ouroboros.Consensus.Shelley.Ledger
  ( BigEndianTxIn (..)
  , GenTx (..)
  , LedgerState (..)
  , ShelleyBlock (..)
  , ShelleyLedgerConfig (..)
  , ShelleyLedgerEvent (..)
  , Ticked (..)
  , Validated (..)
  , mkShelleyBlockConfig
  , shelleyHeaderRaw
  )
import Ouroboros.Consensus.Shelley.Ledger.Config
  ( CodecConfig (..)
  , StorageConfig (..)
  )
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Ouroboros.Consensus.Shelley.Node.Common (ShelleyLeaderCredentials (..))
import Ouroboros.Consensus.Shelley.Node.Praos (praos2SharedBlockForging)
import Test.Cardano.Ledger.Dijkstra.Arbitrary (genSmallDijkstraCertBlockBody)
import Test.Consensus.Shelley.Examples (examplesDijkstra, testShelleyGenesis)
import Test.Consensus.Shelley.MempoolTx (mkTestShelleyTx)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck
import Test.ThreadNet.Infra.Shelley (CoreNode, genCoreNode, mkLeaderCredentials)
import Test.Util.Serialisation.Examples (Examples, Labelled)
import qualified Test.Util.Serialisation.Examples as Examples

tests :: TestTree
tests =
  testGroup
    "Forge"
    [ testProperty "a block announces the endorser block it comes with" prop_announcesEb
    , testProperty "a block without endorser-block transactions announces nothing" prop_noEb
    , testProperty
        "the announced endorser block applies its transactions"
        prop_appliesEndorserBlock
    , testProperty
        "applying an endorser block with events gives the same state, and each transaction's deposits"
        prop_endorserBlockEvents
    , testProperty
        "an endorser block with bad references is rejected the same way with and without events"
        prop_rejectsBadReferences
    , testProperty
        "a client applying a CertRB as node-to-client sends it gets what the node gets"
        prop_appliesInlinedCertRb
    ]

prop_announcesEb :: Property
prop_announcesEb =
  forAllBlind (genCoreNode (SL.KESPeriod 0)) $ \coreNode ->
    forAll genNumEbTxs $ \numEbTxs -> ioProperty $ do
      let ebTxs = take numEbTxs distinctTxs
      (_, ForgeBlockResult blk forgedEb) <- forgeWith coreNode ebTxs
      pure $ case forgedEb of
        Nothing -> counterexample "no endorser block" False
        Just forged ->
          let eb = forgedEbBody forged
           in conjoin
                [ counterexample "the endorser block does not reference the transactions in order" $
                    endorserBlockReferences eb === map reference ebTxs
                , counterexample "forgedEbTxs does not hold the referenced transaction bytes" $
                    toList (forgedEbTxs forged) === map txBytes ebTxs
                , announcement blk
                    === SJust
                      EbReferencesAnnouncement
                        { ebReferencesAnnouncementHash = unsafeMakeSafeHash (endorserBlockHash eb)
                        , ebReferencesAnnouncementSize = encodeEndorserBlockSize eb
                        }
                , counterexample "the block does not match its header" $
                    blockMatchesHeader (getHeader blk) blk
                ]

prop_noEb :: Property
prop_noEb =
  forAllBlind (genCoreNode (SL.KESPeriod 0)) $ \coreNode -> ioProperty $ do
    (_, ForgeBlockResult blk forgedEb) <- forgeWith coreNode []
    pure $ (announcement blk, isJust forgedEb) === (SNothing, False)

prop_appliesEndorserBlock :: Property
prop_appliesEndorserBlock =
  forAllBlind (genCoreNode (SL.KESPeriod 0)) $ \coreNode ->
    forAll genEbTxs $ \ebTxs -> ioProperty $ do
      (cfg, ForgeBlockResult blk (Just forged)) <- forgeWith coreNode ebTxs
      SJust ann <- pure $ announcement blk
      let announcing = announcedIn (blockSlot blk) ann exampleLedgerState
      Right (LedgerResult{lrResult = after}, totals) <-
        applyForgedEb OmitLedgerEvents cfg forged announcing
      pure $
        recordsAnnouncement blk ann announcing
          .&&. createsOutputs ebTxs after
          .&&. totalTxs totals === fromIntegral (length ebTxs)
 where
  recordsAnnouncement blk ann announcing =
    ledgerAnnouncedLeiosPoint announcing
      === Just (MkLeiosPoint (blockSlot blk) (extractHash (ebReferencesAnnouncementHash ann)))

  createsOutputs ebTxs after =
    let utxo = utxoAfter after
     in conjoin
          [ Map.member (BigEndianTxIn (TxIn txid minBound)) utxo
              & counterexample ("output of " <> show txid <> " missing")
          | ShelleyTx txid _ <- ebTxs
          ]

-- | Asking for ledger events changes only the events, not the result.
--
-- With 'OmitLedgerEvents', as the LedgerDB applies it, an endorser block gives
-- no events. With 'ComputeLedgerEvents', it gives the same ledger state and
-- UTxO, and one 'TotalDeposits' event for each of its transactions, in order.
prop_endorserBlockEvents :: Property
prop_endorserBlockEvents =
  forAllBlind (genCoreNode (SL.KESPeriod 0)) $ \coreNode ->
    forAll genEbTxs $ \ebTxs -> ioProperty $ do
      (cfg, ForgeBlockResult blk (Just forged)) <- forgeWith coreNode ebTxs
      SJust ann <- pure $ announcement blk
      let announcing = announcedIn (blockSlot blk) ann exampleLedgerState
      Right (LedgerResult{lrEvents = omitted, lrResult = withoutEvents}, _) <-
        applyForgedEb OmitLedgerEvents cfg forged announcing
      Right (LedgerResult{lrEvents = events, lrResult = withEvents}, _) <-
        applyForgedEb ComputeLedgerEvents cfg forged announcing
      pure $
        conjoin
          [ counterexample "events without ComputeLedgerEvents" $ null omitted
          , counterexample "the state differs with events" $
              forgetLedgerTables withEvents === forgetLedgerTables withoutEvents
          , counterexample "the UTxO differs with events" $
              utxoAfter withEvents === utxoAfter withoutEvents
          , counterexample "the deposit events are not the transactions' own, in order" $
              depositsOf events === [h | ShelleyTx (TxId h) _ <- ebTxs]
          ]

-- | A client that runs its own ledger, such as db-sync, must end up with the
-- same ledger as the node.
--
-- The node applies the endorser block on its own, then the CertRB. The client
-- gets the CertRB as node-to-client sends it, with the endorser block's
-- transactions in its body, and applies it with 'applyInlinedEndorserBlockTxs'.
-- Both must give the same ledger state, UTxO and deposit events. The block
-- must come back as it is on chain, with no transactions, so the client can
-- apply it next.
--
-- A block that certifies nothing comes back as it is, with no changes.
prop_appliesInlinedCertRb :: Property
prop_appliesInlinedCertRb =
  forAllBlind (genCoreNode (SL.KESPeriod 0)) $ \coreNode ->
    forAll genEbTxs $ \ebTxs ->
      forAllBlind (genSmallDijkstraCertBlockBody @DijkstraEra) $ \certBody -> ioProperty $ do
        (cfg, ForgeBlockResult blk (Just forged)) <- forgeWith coreNode ebTxs
        SJust ann <- pure $ announcement blk
        let announcing = announcedIn (blockSlot blk) ann exampleLedgerState
            -- The block that certifies the endorser block, as the node stores it.
            certRb = withBody certBody blk
        Right sent <- pure $ inlineEndorserBlockTxs (serialisedForgedEb forged) certRb
        Right LedgerResult{lrEvents = nodeEvents, lrResult = node} <-
          applyForgedEb ComputeLedgerEvents cfg forged announcing
        Right (LedgerResult{lrEvents = clientEvents, lrResult = client}, bare) <-
          applyInlined ComputeLedgerEvents cfg sent announcing
        Right (LedgerResult{lrEvents = omitted, lrResult = clientWithoutEvents}, _) <-
          applyInlined OmitLedgerEvents cfg sent announcing
        Right (LedgerResult{lrEvents = noEvents, lrResult = unchanged}, same) <-
          applyInlined ComputeLedgerEvents cfg blk announcing
        pure $
          conjoin
            [ counterexample "the state differs from the node's" $
                forgetLedgerTables client === forgetLedgerTables node
            , counterexample "the UTxO differs from the node's" $
                utxoAfter client === utxoAfter node
            , counterexample "the deposit events differ from the node's" $
                depositsOf clientEvents === depositsOf nodeEvents
            , counterexample "the state differs without events" $
                forgetLedgerTables clientWithoutEvents === forgetLedgerTables node
            , counterexample "events without ComputeLedgerEvents" $ null omitted
            , counterexample "the block is not back to how the node stores it" $
                bodyHash bare === bodyHash certRb
            , counterexample "a block that certifies nothing changed" $
                conjoin
                  [ blockHash same === blockHash blk
                  , bodyHash same === bodyHash blk
                  , forgetLedgerTables unchanged === forgetLedgerTables announcing
                  , utxoAfter unchanged === utxoOf exampleValues
                  , property (null noEvents)
                  ]
            ]
 where
  withBody body blk =
    let Ledger.Block hdr _ = shelleyBlockRaw blk
     in blk{shelleyBlockRaw = Ledger.Block hdr body}

  bodyHash blk = let Ledger.Block _ body = shelleyBlockRaw blk in hashBlockBody body

  applyInlined evs cfg =
    applyInlinedEndorserBlockTxs
      evs
      (topLevelConfigLedger cfg)
      readExampleTables

-- | A bad endorser block is rejected the same way with and without events.
--
-- With events, the references are checked by our copy of the ledger's checks.
-- This makes sure the copy matches the ledger: not announced, wrong hash, and
-- already applied.
prop_rejectsBadReferences :: Property
prop_rejectsBadReferences =
  forAllBlind (genCoreNode (SL.KESPeriod 0)) $ \coreNode ->
    forAll genEbTxs $ \ebTxs -> ioProperty $ do
      (cfg, ForgeBlockResult blk (Just forged)) <- forgeWith coreNode ebTxs
      SJust ann <- pure $ announcement blk
      let announcing = announcedIn (blockSlot blk) ann exampleLedgerState
          check (name, st, expected) = do
            omitted <- rejection OmitLedgerEvents cfg forged st
            computed <- rejection ComputeLedgerEvents cfg forged st
            pure $
              counterexample name $
                conjoin
                  [ counterexample "not the expected failure without events" $
                      fmap (map expected) omitted === Just [True]
                  , counterexample "different failures with events" $
                      computed === omitted
                  ]
      conjoin
        <$> mapM
          check
          [
            ( "not announced"
            , withAnnouncement (const SNothing) announcing
            , \case Dijkstra.EbWasNotAnnouncedInEB{} -> True; _ -> False
            )
          ,
            ( "announced with another hash"
            , announcedIn (blockSlot blk) ann{ebReferencesAnnouncementHash = otherHash} exampleLedgerState
            , \case Dijkstra.EbAnnouncementHashMismatchInEB{} -> True; _ -> False
            )
          ,
            ( "already applied"
            , withAnnouncement (fmap (\a -> a{ebIsApplied = True})) announcing
            , \case Dijkstra.EbAlreadyAppliedInEB{} -> True; _ -> False
            )
          ]
 where
  withAnnouncement f st =
    st{shelleyLedgerState = shelleyLedgerState st & nesEsL . esLStateL . lsLastEbAnnouncementL %~ f}

  otherHash = unsafeMakeSafeHash (Hash.castHash (Hash.hashWith @HASH id (BS.singleton 1)))

-- | Why the endorser block is rejected, or 'Nothing' if it applies.
--
-- The rejection is thrown only once the result is used, so it is used inside
-- the 'try'.
rejection ::
  ComputeLedgerEvents ->
  TopLevelConfig StandardDijkstraBlock ->
  ForgedEndorserBlock ->
  LedgerState StandardDijkstraBlock EmptyMK ->
  IO (Maybe [Dijkstra.EbPredFailure DijkstraEra])
rejection evs cfg forged st = do
  result <- try $ do
    Right LedgerResult{lrEvents, lrResult} <- applyForgedEb evs cfg forged st
    _ <- evaluate (length lrEvents)
    evaluate (shelleyLedgerState lrResult)
  pure $ case result of
    Left (InvalidEndorserBlockReferences failures _) -> Just (toList failures)
    Right _ -> Nothing

-- | Transactions for an endorser block that applies on the example ledger
-- state.
genEbTxs :: Gen [GenTx StandardDijkstraBlock]
genEbTxs = map withExampleOutput . flip take distinctTxs <$> genNumEbTxs

-- | Apply the endorser block forged with a block, on the state that block left.
applyForgedEb ::
  ComputeLedgerEvents ->
  TopLevelConfig StandardDijkstraBlock ->
  ForgedEndorserBlock ->
  LedgerState StandardDijkstraBlock EmptyMK ->
  IO
    ( Either
        ApplyEndorserBlockError
        ( LedgerResult StandardDijkstraBlock (LedgerState StandardDijkstraBlock DiffMK)
        , TxsTotals
        )
    )
applyForgedEb evs cfg forged =
  applyEndorserBlock
    evs
    (topLevelConfigLedger cfg)
    readExampleTables
    (serialisedForgedEb forged)

-- | The IDs of the transactions applied, in order.
depositsOf :: [ShelleyLedgerEvent DijkstraEra] -> [SafeHash EraIndependentTxBody]
depositsOf events =
  [ h
  | ShelleyLedgerEventEB
      (Dijkstra.UtxowEvent (Alonzo.WrappedShelleyEraEvent (Shelley.UtxoEvent (Alonzo.TotalDeposits h _)))) <-
      events
  ]

-- | The endorser block forged with a block, as the LeiosDB stores it.
serialisedForgedEb :: ForgedEndorserBlock -> SerialisedEndorserBlock
serialisedForgedEb forged =
  MkSerialisedEndorserBlock
    (serialiseEndorserBlock (forgedEbBody forged))
    (MkLeiosTx <$> toList (forgedEbTxs forged))

-- | The transaction, paying out a copy of the example UTxO's output, so that
-- applying it changes the UTxO.
withExampleOutput :: GenTx StandardDijkstraBlock -> GenTx StandardDijkstraBlock
withExampleOutput (ShelleyTx _ tx) =
  mkTestShelleyTx $
    unwrapMempoolTx tx & bodyTxL . outputsTxBodyL .~ StrictSeq.fromList exampleTxOuts
 where
  exampleTxOuts = Map.elems $ utxoOf exampleValues

-- | The example ledger state, recording that the block in the given slot
-- announced this endorser block.
announcedIn ::
  SlotNo ->
  EbReferencesAnnouncement ->
  LedgerState StandardDijkstraBlock EmptyMK ->
  LedgerState StandardDijkstraBlock EmptyMK
announcedIn slot ann st =
  st
    { shelleyLedgerState =
        shelleyLedgerState st
          & nesEsL . esLStateL . lsLastEbAnnouncementL
            .~ SJust
              EbAnnouncement
                { ebAnnouncement = ann
                , ebAnnouncementSlotNo = slot
                , ebAnnouncedInBlockHeader = unsafeMakeSafeHash (Hash.castHash (Hash.hashWith @HASH id BS.empty))
                , ebIsApplied = False
                }
    }

-- | The example ledger state, with room for the references of the endorser
-- block 'forgeWith' forges.
exampleLedgerState :: LedgerState StandardDijkstraBlock EmptyMK
exampleLedgerState =
  st
    { shelleyLedgerState =
        shelleyLedgerState st
          & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockReferencesSizeL .~ 512 * 1024
    }
 where
  st = example Examples.exampleLedgerState

-- | The UTxO of the example ledger state.
exampleValues :: LedgerState StandardDijkstraBlock ValuesMK
exampleValues = unstowLedgerTables exampleLedgerState

-- | Read the ledger tables from the example UTxO.
readExampleTables :: ReadLedgerTables IO StandardDijkstraBlock
readExampleTables _keys = pure $ projectLedgerTables exampleValues

-- | The UTxO of a ledger state.
utxoOf ::
  LedgerState StandardDijkstraBlock ValuesMK ->
  Map.Map
    (Tables.TxIn StandardDijkstraBlock)
    (Tables.TxOut StandardDijkstraBlock)
utxoOf = getValuesMK . getLedgerTables . projectLedgerTables

-- | The UTxO after applying changes to the example UTxO.
utxoAfter ::
  LedgerState StandardDijkstraBlock DiffMK ->
  Map.Map
    (Tables.TxIn StandardDijkstraBlock)
    (Tables.TxOut StandardDijkstraBlock)
utxoAfter = utxoOf . applyDiffs exampleValues

-- | A number of endorser-block transactions.
-- 'Ouroboros.Consensus.Leios.Types.encodeEndorserBlock' writes a
-- longer map header from 24 and from 256 references.
genNumEbTxs :: Gen Int
genNumEbTxs =
  frequency
    [ (1, elements [1, 23, 24, 255, 256])
    , (3, chooseInt (1, 300))
    ]

-- | Forge the block after the example ledger state, with the given endorser
-- block transactions and no ranking block transactions. Also return the
-- config of the forge.
forgeWith ::
  CoreNode StandardCrypto ->
  [GenTx StandardDijkstraBlock] ->
  IO (TopLevelConfig StandardDijkstraBlock, ForgeBlockResult StandardDijkstraBlock)
forgeWith coreNode ebTxs = fmap ((,) topLevelConfig) $ do
  hotKey <-
    instantiatePraosCredentials
      (SL.maxKESEvo globals)
      nullTracer
      (praosCanBeLeaderCredentialsSource praosCanBeLeader)
  forgeBlock
    (praos2SharedBlockForging hotKey slotToPeriod credentials)
    ForgeBlockArgs
      { fbConfig = topLevelConfig
      , fbCurrentBlockNo = BlockNo 4
      , fbCurrentSlotNo = slot
      , fbPerasCert = Nothing
      , fbCurrentTickedLedgerState = tickedDijkstraLedgerState
      , fbTxs = []
      , fbEbTxs =
          [ ShelleyValidatedTx txid $
              SL.unsafeMakeValidatedTx
                globals
                (SL.mkMempoolEnv newEpochState slot)
                (SL.mkMempoolState newEpochState)
                (unwrapMempoolTx tx)
          | ShelleyTx txid tx <- ebTxs
          ]
      , fbIsLeader = PraosIsLeader $ Leios.hbrVrfRes (rawHeaderBody (getHeader exampleDijkstraBlock))
      , fbLeiosCert = Nothing
      }
 where
  slot = SlotNo 10
  credentials = mkLeaderCredentials coreNode
  praosCanBeLeader = shelleyLeaderCredentialsCanBeLeader credentials

  slotToPeriod (SlotNo slotNo) =
    SL.KESPeriod $ fromIntegral $ slotNo `div` SL.slotsPerKESPeriod globals

  topLevelConfig =
    TopLevelConfig
      { topLevelConfigProtocol =
          LeiosConfig $
            PraosConfig
              { praosParams =
                  PraosParams
                    { praosSlotsPerKESPeriod = SL.slotsPerKESPeriod globals
                    , praosLeaderF = SL.activeSlotCoeff globals
                    , praosSecurityParam = SecurityParam $ SL.securityParameter globals
                    , praosMaxKESEvo = SL.maxKESEvo globals
                    , praosMaxMajorPV = MaxMajorProtVer $ SL.pvMajor protVer
                    , praosRandomnessStabilisationWindow = SL.randomnessStabilisationWindow globals
                    }
              , praosEpochInfo = fixedEpochInfo (EpochSize 4) (slotLengthFromSec 7)
              }
      , topLevelConfigLedger = ledgerConfig
      , topLevelConfigBlock =
          mkShelleyBlockConfig
            protVer
            testShelleyGenesis
            [praosCanBeLeaderColdVerKey praosCanBeLeader]
      , topLevelConfigCodec = ShelleyCodecConfig
      , topLevelConfigStorage =
          ShelleyStorageConfig
            (SL.slotsPerKESPeriod globals)
            (SecurityParam $ SL.securityParameter globals)
      , topLevelConfigCheckpoints = emptyCheckpointsMap
      }

  protVer = newEpochState ^. nesEsL . curPParamsEpochStateL . ppProtocolVersionL
  ledgerConfig = example Examples.exampleLedgerConfig
  globals = shelleyLedgerGlobals ledgerConfig

  tickedDijkstraLedgerState =
    TickedShelleyLedgerState
      { untickedShelleyLedgerTip = shelleyLedgerTip ledgerState
      , tickedShelleyLedgerTransition = shelleyLedgerTransition ledgerState
      , tickedShelleyLedgerState = newEpochState
      , tickedShelleyLedgerTables = shelleyLedgerTables ledgerState
      }

  -- The 'maxEndorserBlockReferencesSize' of the example parameters is smaller
  -- than the endorser block of the example transaction.
  newEpochState =
    shelleyLedgerState ledgerState
      & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockReferencesSizeL .~ 512 * 1024

  ledgerState = example Examples.exampleLedgerState

announcement :: StandardDijkstraBlock -> StrictMaybe EbReferencesAnnouncement
announcement = Leios.hbrEbReferencesAnnouncement . rawHeaderBody . getHeader

rawHeaderBody :: Header StandardDijkstraBlock -> Leios.HeaderBodyRaw StandardCrypto
rawHeaderBody = getMemoRawType . Leios.headerBody . shelleyHeaderRaw

exampleTx :: GenTx StandardDijkstraBlock
exampleTx = example Examples.exampleGenTx

-- | Copies of 'exampleTx' with different fees, so that each copy has
-- different bytes and a reordered endorser block has a different hash.
distinctTxs :: [GenTx StandardDijkstraBlock]
distinctTxs =
  [ mkTestShelleyTx (unwrapMempoolTx tx & bodyTxL . feeTxBodyL .~ Coin fee)
  | let ShelleyTx _ tx = exampleTx
  , fee <- [1 ..]
  ]

-- | The reference that an endorser block holds for a transaction: the
-- Blake2b-256 hash and the length of the transaction bytes.
reference :: GenTx StandardDijkstraBlock -> (TxHash, BytesSize)
reference tx =
  ( Hash.castHash (Hash.hashWith @HASH id (txBytes tx))
  , fromIntegral (BS.length (txBytes tx))
  )

-- | The bytes of a transaction that an endorser block references: the
-- block-body encoding, which keeps the @is_valid@ flag.
txBytes :: GenTx StandardDijkstraBlock -> BS.ByteString
txBytes (ShelleyTx _ tx) = originalBytes (unwrapMempoolTx tx)

exampleDijkstraBlock :: StandardDijkstraBlock
exampleDijkstraBlock = example Examples.exampleBlock

example :: (Examples StandardDijkstraBlock -> Labelled b) -> b
example field = case field examplesDijkstra of
  (_, x) : _ -> x
  [] -> error "no example"
