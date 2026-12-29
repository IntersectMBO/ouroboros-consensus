{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Consensus.Shelley.LedgerTables (tests) where

import qualified Cardano.Ledger.Api.Era as L
import qualified Cardano.Ledger.BaseTypes as L
import qualified Cardano.Ledger.Shelley.API.Types as L
import Data.MemPack
import Data.Proxy
import Data.SOP.BasicFunctors
import Data.SOP.Constraint
import Data.SOP.Strict
import Ouroboros.Consensus.Cardano.Block (CardanoShelleyEras)
import Ouroboros.Consensus.Ledger.Tables
import Ouroboros.Consensus.Shelley.Eras
import Ouroboros.Consensus.Shelley.HFEras ()
import Ouroboros.Consensus.Shelley.Ledger
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Test.Cardano.Ledger.Alonzo.Binary.Twiddle ()
import Test.Cardano.Ledger.Babbage.Arbitrary ()
import Test.Cardano.Ledger.Babbage.Binary.Twiddle ()
import Test.Cardano.Ledger.Conway.Arbitrary ()
import Test.Cardano.Ledger.Dijkstra.Arbitrary ()
import Test.Consensus.Shelley.Generators ()
import Test.Consensus.Shelley.MockCrypto (CanMock)
import Test.LedgerTables
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck
import Test.Util.TestEnv (adjustQuickCheckTests)

tests :: TestTree
tests =
  testGroup "LedgerTables"
    . (testProperty "Serializing BigEndianTxIn preserves order" testBigEndianTxInPreservesOrder :)
    . (testProperty "Serializing TxIn fails to preserve order" (expectFailure testTxInPreservesOrder) :)
    . (testProperty "BigEndianTxIn roundtrips" testBigEndianRoundtrips :)
    . hcollapse
    . hcmap (Proxy @TestLedgerTables) (K . f)
    $ (hpure Proxy :: NP Proxy (CardanoShelleyEras StandardCrypto))
 where
  f :: forall blk. TestLedgerTables blk => Proxy blk -> TestTree
  f _ =
    -- A Conway or Dijkstra ledger state takes a third of a second to generate,
    -- whatever its size.
    adjustQuickCheckTests (`div` 10) $
      testGroup
        (L.eraName @(ShelleyBlockLedgerEra blk))
        [ testProperty "Stowable laws" (prop_stowable_laws @blk)
        , testProperty "HasLedgerTables laws" (prop_hasledgertables_laws @blk)
        ]

class
  ( HasLedgerTables LedgerState blk
  , CanStowLedgerTables (LedgerState blk)
  , (Show `And` Arbitrary) (LedgerState blk EmptyMK)
  , (Show `And` Arbitrary) (LedgerState blk ValuesMK)
  , (Show `And` Arbitrary) (LedgerTables blk ValuesMK)
  , L.Era (ShelleyBlockLedgerEra blk)
  , Show (TxIn blk)
  , Show (TxOut blk)
  ) =>
  TestLedgerTables blk

instance
  ( HasLedgerTables LedgerState blk
  , CanStowLedgerTables (LedgerState blk)
  , (Show `And` Arbitrary) (LedgerState blk EmptyMK)
  , (Show `And` Arbitrary) (LedgerState blk ValuesMK)
  , (Show `And` Arbitrary) (LedgerTables blk ValuesMK)
  , L.Era (ShelleyBlockLedgerEra blk)
  , Show (TxIn blk)
  , Show (TxOut blk)
  ) =>
  TestLedgerTables blk

instance
  ( CanMock proto era
  , Arbitrary (LedgerState (ShelleyBlock proto era) EmptyMK)
  ) =>
  Arbitrary (LedgerTables (ShelleyBlock proto era) ValuesMK)
  where
  arbitrary = projectLedgerTables @LedgerState . unstowLedgerTables <$> arbitrary

testBigEndianTxInPreservesOrder :: L.TxId -> L.TxIx -> L.TxIx -> Property
testBigEndianTxInPreservesOrder txid txix1 txix2 =
  let b1 = packByteString (BigEndianTxIn $ L.TxIn txid txix1)
      b2 = packByteString (BigEndianTxIn $ L.TxIn txid txix2)
   in counterexample (show b1 <> " " <> show b2) $ compare b1 b2 === compare txix1 txix2

testBigEndianRoundtrips :: L.TxIn -> Property
testBigEndianRoundtrips txin =
  case unpack (pack txin) of
    Left err -> counterexample ("unpack failed with error: " ++ show err) False
    Right v -> v === txin

testTxInPreservesOrder :: L.TxId -> L.TxIx -> L.TxIx -> Property
testTxInPreservesOrder txid txix1 txix2 =
  let b1 = packByteString (L.TxIn txid txix1)
      b2 = packByteString (L.TxIn txid txix2)
   in counterexample (show b1 <> " " <> show b2) $ compare b1 b2 === compare txix1 txix2
