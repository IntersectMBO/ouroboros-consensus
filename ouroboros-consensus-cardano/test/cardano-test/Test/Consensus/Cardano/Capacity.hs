{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Only Dijkstra allows an endorser block to hold anything, and it reads the
-- endorser-block capacity from its protocol parameters, as long as the
-- committee can reach a quorum.
module Test.Consensus.Cardano.Capacity (tests) where

import Cardano.Crypto.Leios (LeiosCommittee (..), LeiosSeat (..))
import Cardano.Ledger.BaseTypes (StrictMaybe (SNothing), boundRational)
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Dijkstra.PParams
  ( ppLeiosQuorumStakeThresholdL
  , ppMaxEndorserBlockExUnitsL
  , ppMaxEndorserBlockReferencesSizeL
  , ppMaxEndorserBlockTxsSizeL
  , ppMaxRefScriptSizePerEndorserBlockL
  )
import qualified Cardano.Ledger.Genesis as Genesis
import Cardano.Ledger.Plutus.ExUnits (ExUnits (..), OrdExUnits (..))
import Cardano.Ledger.Shelley.API (ShelleyGenesis (..))
import Cardano.Ledger.Shelley.LedgerState (curPParamsEpochStateL, esSnapshotsL, nesEsL)
import Cardano.Ledger.Shelley.Translation
  ( emptyFromByronTranslationContext
  )
import Cardano.Ledger.State (ssLeiosCommitteeL, ssStakeSetL)
import Cardano.Slotting.EpochInfo (fixedEpochInfo)
import Data.Maybe (fromJust)
import qualified Data.Measure as Measure
import Data.Proxy (Proxy (..))
import Lens.Micro ((&), (.~))
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( slotLengthFromSec
  )
import Ouroboros.Consensus.Byron.Ledger
  ( ByronBlock
  , byronLedgerState
  , byronLedgerTransition
  )
import Ouroboros.Consensus.Byron.Ledger.Ledger
  ( Ticked (TickedByronLedgerState)
  )
import Ouroboros.Consensus.Cardano.CanHardFork ()
import Ouroboros.Consensus.Ledger.Basics
  ( LedgerConfig
  , LedgerState
  , TickedLedgerState
  )
import Ouroboros.Consensus.Ledger.SupportsMempool
  ( ByteSize32 (..)
  , IgnoringOverflow (..)
  , TxLimits (..)
  , TxMeasure (..)
  )
import Ouroboros.Consensus.Ledger.Tables
import Ouroboros.Consensus.Protocol.Praos (Praos)
import Ouroboros.Consensus.Protocol.Praos2 (Praos2)
import Ouroboros.Consensus.Protocol.TPraos (TPraos)
import Ouroboros.Consensus.Shelley.Eras
import Ouroboros.Consensus.Shelley.HFEras ()
import Ouroboros.Consensus.Shelley.Ledger
  ( ShelleyBlock
  , ShelleyLedgerConfig
  , mkShelleyLedgerConfig
  )
import Ouroboros.Consensus.Shelley.Ledger.Ledger
  ( LedgerState (ShelleyLedgerState)
  , Ticked (TickedShelleyLedgerState)
  )
import Ouroboros.Consensus.Shelley.Ledger.Mempool
  ( AlonzoMeasure (..)
  , DijkstraEbMeasure (..)
  , RefScriptSize (..)
  , fromExUnits
  )
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Test.Cardano.Ledger.Dijkstra.Arbitrary ()
import Test.Cardano.Ledger.Shelley.Examples (testShelleyGenesis)
import Test.Consensus.Byron.Generators
  ( genByronLedgerConfig
  , genByronLedgerState
  )
import Test.Consensus.Cardano.MockCrypto (MockCryptoCompatByron)
import Test.Consensus.Shelley.Generators ()
import Test.Tasty
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.QuickCheck

type Crypto = MockCryptoCompatByron

tests :: TestTree
tests =
  testGroup
    "Endorser-block capacity"
    [ testProperty "Byron" prop_byron
    , testProperty "Shelley" $
        prop_shelleyBased @(TPraos Crypto) @ShelleyEra
          (pure emptyFromByronTranslationContext)
    , testProperty "Allegra" $
        prop_shelleyBased @(TPraos Crypto) @AllegraEra (pure Genesis.NoGenesis)
    , testProperty "Mary" $
        prop_shelleyBased @(TPraos Crypto) @MaryEra (pure Genesis.NoGenesis)
    , testProperty "Alonzo" $
        prop_shelleyBased @(TPraos Crypto) @AlonzoEra arbitrary
    , testProperty "Babbage" $
        prop_shelleyBased @(Praos Crypto) @BabbageEra (pure Genesis.NoGenesis)
    , testProperty "Conway" $
        prop_shelleyBased @(Praos Crypto) @ConwayEra arbitrary
    , testProperty "Dijkstra" prop_dijkstra
    , testProperty "Dijkstra without a quorum" prop_dijkstraNoQuorum
    , testCase "Dijkstra transaction" test_dijkstraTxEbMeasure
    , testProperty "scaling rounds every dimension down" prop_scaleCapacity
    , testProperty "reference bytes bound the transaction count" prop_scaledReferenceCount
    ]

-- | Both endorser-block measures are zero.
prop_capacityHasNoEndorserBlock ::
  forall blk mk.
  TxLimits blk =>
  LedgerConfig blk ->
  TickedLedgerState blk mk ->
  Property
prop_capacityHasNoEndorserBlock cfg st =
  conjoin
    [ counterexample "endorser-block capacity" $
        ebCapacityTxMeasure maxBound cfg st === Measure.zero
    , counterexample "mempool reservation for an endorser block" $
        mempoolEbReservation (Proxy @blk) (ebCapacityTxMeasure maxBound cfg st) === Measure.zero
    ]

prop_byron :: Property
prop_byron =
  forAll genByronLedgerConfig $ \cfg ->
    forAll genByronLedgerState $ \st ->
      prop_capacityHasNoEndorserBlock @ByronBlock cfg (tickByron st)

prop_shelleyBased ::
  forall proto era.
  TxLimits (ShelleyBlock proto era) =>
  Gen (Core.TranslationContext era) ->
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  Property
prop_shelleyBased genTranslationContext st =
  forAllBlind genTranslationContext $ \translationContext ->
    prop_capacityHasNoEndorserBlock @(ShelleyBlock proto era)
      (fixedShelleyLedgerConfig translationContext)
      (tickShelley st)

-- | Each of the four endorser-block parameters lands in its own field of the
-- endorser-block capacity. The values differ, so a swapped lens fails. The
-- references capacity is the parameter minus the 5 bytes of the widest CBOR map
-- header.
--
-- Few runs: setting the parameters forces the whole arbitrary ledger state,
-- which is slow to generate, and the result depends only on the parameters.
prop_dijkstra ::
  LedgerState (ShelleyBlock (Praos2 Crypto) DijkstraEra) EmptyMK ->
  Property
prop_dijkstra st =
  withNumTests 10 $
    forAllBlind arbitrary $ \translationContext ->
      let capacity =
            ebCapacityTxMeasure
              maxBound
              (fixedShelleyLedgerConfig translationContext)
              (withEndorserBlockParams (tickShelley st))
       in conjoin
            [ counterexample "endorser-block capacity" $
                capacity
                  === DijkstraEbMeasure
                    { ebClosureMeasure = TxMeasure closureAlonzo closureRefScripts
                    , txReferencesSize = IgnoringOverflow (ByteSize32 5000)
                    }
            , counterexample "mempool reservation for an endorser block" $
                mempoolEbReservation (Proxy @(ShelleyBlock (Praos2 Crypto) DijkstraEra)) capacity
                  === TxMeasure closureAlonzo closureRefScripts
            ]
 where
  closureAlonzo =
    AlonzoMeasure
      { byteSize = IgnoringOverflow (ByteSize32 1001)
      , exUnits = fromExUnits (ExUnits 2002 3003)
      }
  closureRefScripts = RefScriptSize (IgnoringOverflow (ByteSize32 4004))

-- | All stake sits on a seat without a voting key, so no endorser block can
-- certify and there is no capacity for one.
prop_dijkstraNoQuorum ::
  LedgerState (ShelleyBlock (Praos2 Crypto) DijkstraEra) EmptyMK ->
  Property
prop_dijkstraNoQuorum st =
  withNumTests 10 $
    forAllBlind arbitrary $ \translationContext ->
      prop_capacityHasNoEndorserBlock @(ShelleyBlock (Praos2 Crypto) DijkstraEra)
        (fixedShelleyLedgerConfig translationContext)
        (withoutQuorum (tickShelley st))
 where
  withoutQuorum (TickedShelleyLedgerState tip transition nes ledgerTables) =
    TickedShelleyLedgerState
      tip
      transition
      ( nes
          & nesEsL . esSnapshotsL . ssStakeSetL . ssLeiosCommitteeL
            .~ LeiosCommittee (pure LeiosSeat{seatWeight = 1, seatVKey = SNothing})
          & nesEsL . curPParamsEpochStateL . ppLeiosQuorumStakeThresholdL .~ maxBound
      )
      ledgerTables

-- | A Dijkstra transaction costs its block measure in the closure, and the
-- reference 'Ouroboros.Consensus.Leios.Types.encodeEndorserBlock' writes for its
-- byte size. The reference-scripts size differs from the byte size, so
-- reading the wrong field fails.
test_dijkstraTxEbMeasure :: Assertion
test_dijkstraTxEbMeasure =
  txEbMeasure
    (Proxy @(ShelleyBlock (Praos2 Crypto) DijkstraEra))
    (TxMeasure alonzo refScripts)
    @?= DijkstraEbMeasure
      { ebClosureMeasure = TxMeasure alonzo refScripts
      , -- 34 bytes for the hash, 3 bytes for a size of 300
        txReferencesSize = IgnoringOverflow (ByteSize32 37)
      }
 where
  alonzo =
    AlonzoMeasure
      { byteSize = IgnoringOverflow (ByteSize32 300)
      , exUnits = fromExUnits (ExUnits 1 2)
      }
  refScripts = RefScriptSize (IgnoringOverflow (ByteSize32 10))

-- | Distinct, non-divisible dimensions catch omissions and rounding up. Large
-- execution budgets also check that scaling does not lose integer precision.
prop_scaleCapacity ::
  LedgerState (ShelleyBlock (Praos2 Crypto) DijkstraEra) EmptyMK ->
  Property
prop_scaleCapacity st =
  withNumTests 10 $
    forAllBlind arbitrary $ \translationContext ->
      let TickedShelleyLedgerState tip transition nes ledgerTables =
            withEndorserBlockParams (tickShelley st)
          scaledState =
            TickedShelleyLedgerState
              tip
              transition
              ( nes
                  & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockExUnitsL
                    .~ OrdExUnits (ExUnits 2002 9007199254740999)
                  & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockReferencesSizeL .~ 5010
              )
              ledgerTables
          capacity factor =
            ebCapacityTxMeasure factor (fixedShelleyLedgerConfig translationContext) scaledState
       in conjoin
            [ counterexample "full capacity" $ capacity maxBound === fullCapacity
            , counterexample "zero capacity" $ capacity minBound === Measure.zero
            , counterexample "positive factor rounds every dimension to zero" $
                capacity (fromJust (boundRational (1 / 10 ^ (19 :: Int)))) === Measure.zero
            , counterexample "each dimension rounds down without losing precision" $
                capacity (fromJust (boundRational (1 / 10)))
                  === DijkstraEbMeasure
                    { ebClosureMeasure =
                        TxMeasure
                          (AlonzoMeasure (IgnoringOverflow (ByteSize32 100)) (fromExUnits (ExUnits 200 900719925474099)))
                          (RefScriptSize (IgnoringOverflow (ByteSize32 400)))
                    , txReferencesSize = IgnoringOverflow (ByteSize32 500)
                    }
            ]
 where
  fullCapacity =
    DijkstraEbMeasure
      { ebClosureMeasure =
          TxMeasure
            (AlonzoMeasure (IgnoringOverflow (ByteSize32 1001)) (fromExUnits (ExUnits 2002 9007199254740999)))
            (RefScriptSize (IgnoringOverflow (ByteSize32 4004)))
      , txReferencesSize = IgnoringOverflow (ByteSize32 5005)
      }

-- | Every transaction pays for a reference. The closure's byte and execution
-- limits have room for eight transactions, but the scaled reference-byte limit
-- holds only seven, so it also enforces the scaled transaction-count bound.
prop_scaledReferenceCount ::
  LedgerState (ShelleyBlock (Praos2 Crypto) DijkstraEra) EmptyMK ->
  Property
prop_scaledReferenceCount st =
  withNumTests 10 $
    forAllBlind arbitrary $ \translationContext ->
      let TickedShelleyLedgerState tip transition nes ledgerTables =
            withEndorserBlockParams (tickShelley st)
          scaledState =
            TickedShelleyLedgerState
              tip
              transition
              (nes & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockReferencesSizeL .~ (15 * 35 + 5))
              ledgerTables
          capacity =
            ebCapacityTxMeasure
              (fromJust (boundRational (1 / 2)))
              (fixedShelleyLedgerConfig translationContext)
              scaledState
       in conjoin
            [ counterexample "seven references fit" (totalMeasure 7 Measure.<= capacity)
            , counterexample "eight references exceed the scaled reference-byte limit" $
                not (totalMeasure 8 Measure.<= capacity)
            ]
 where
  transaction =
    txEbMeasure
      (Proxy @(ShelleyBlock (Praos2 Crypto) DijkstraEra))
      ( TxMeasure
          (AlonzoMeasure (IgnoringOverflow (ByteSize32 1)) (fromExUnits (ExUnits 1 1)))
          (RefScriptSize (IgnoringOverflow (ByteSize32 1)))
      )
  totalMeasure n = foldr Measure.plus Measure.zero (replicate n transaction)

{-------------------------------------------------------------------------------
  Fixtures
-------------------------------------------------------------------------------}

withEndorserBlockParams ::
  TickedLedgerState (ShelleyBlock (Praos2 Crypto) DijkstraEra) mk ->
  TickedLedgerState (ShelleyBlock (Praos2 Crypto) DijkstraEra) mk
withEndorserBlockParams (TickedShelleyLedgerState tip transition nes ledgerTables) =
  TickedShelleyLedgerState
    tip
    transition
    ( nes
        & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockTxsSizeL .~ 1001
        & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockExUnitsL
          .~ OrdExUnits (ExUnits 2002 3003)
        & nesEsL . curPParamsEpochStateL . ppMaxRefScriptSizePerEndorserBlockL .~ 4004
        & nesEsL . curPParamsEpochStateL . ppMaxEndorserBlockReferencesSizeL .~ 5005
        -- Any committee reaches a zero threshold.
        & nesEsL . curPParamsEpochStateL . ppLeiosQuorumStakeThresholdL .~ minBound
    )
    ledgerTables

fixedShelleyLedgerConfig ::
  Core.TranslationContext era ->
  ShelleyLedgerConfig era
fixedShelleyLedgerConfig translationContext =
  mkShelleyLedgerConfig
    testShelleyGenesis
    translationContext
    (fixedEpochInfo (sgEpochLength testShelleyGenesis) (slotLengthFromSec 2))

tickByron :: LedgerState ByronBlock mk -> TickedLedgerState ByronBlock mk
tickByron st =
  TickedByronLedgerState
    (byronLedgerState st)
    (byronLedgerTransition st)

tickShelley ::
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  TickedLedgerState (ShelleyBlock proto era) EmptyMK
tickShelley (ShelleyLedgerState tip state transition ledgerTables) =
  TickedShelleyLedgerState tip transition state ledgerTables
