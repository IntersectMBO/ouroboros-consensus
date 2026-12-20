{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Consensus.Mempool.Fairness.TestBlock
  ( TestBlock
  , TestBlock.PayloadDependentState (..)
  , Tx
  , mkGenTx
  , mkRectifyingGenTx
  , txSize
  , unGenTx
  ) where

import Cardano.Base.Bytes (byteArrayFromByteString)
import qualified Codec.CBOR.Decoding as CBOR
import qualified Codec.CBOR.Encoding as CBOR
import Codec.CBOR.Write (toStrictByteString)
import Codec.Serialise
import Control.DeepSeq (NFData)
import qualified Data.Map.Strict as Map
import qualified Data.Measure as Measure
import Data.Void (Void)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
import qualified Ouroboros.Consensus.Block as Block
import Ouroboros.Consensus.Ledger.Abstract
  ( LedgerTables (..)
  , ValuesMK (..)
  , convertMapKind
  )
import qualified Ouroboros.Consensus.Ledger.Abstract as Ledger
import qualified Ouroboros.Consensus.Ledger.SupportsMempool as Ledger
import Ouroboros.Consensus.Ledger.Tables.Utils
import Ouroboros.Consensus.Leios.Types (LeiosTx (..), hashLeiosTx)
import Ouroboros.Consensus.Storage.LedgerDB
import Ouroboros.Consensus.Ticked (Ticked)
import Ouroboros.Consensus.Util.IndexedMemPack
import Test.Util.TestBlock (TestBlockWith)
import qualified Test.Util.TestBlock as TestBlock

type TestBlock = TestBlockWith Tx

-- We use 'Test.Util.TestBlock' because, even though it contains a lot of
-- information we do not actually need for the mempool fairness tests, it
-- already defines most of the many type classes that are needed to open a
-- mempool.

-- | The fairness test for transaction sizes only cares about said aspect.
--
-- We do need to keep track of the transaction id.
--
-- All transactions will be accepted by the mempool.
data Tx = Tx {txNumber :: Int, txSize :: Ledger.ByteSize32, txCanonical :: Bool}
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (NoThunks, NFData)

{-------------------------------------------------------------------------------
  Payload semantics
-------------------------------------------------------------------------------}

instance TestBlock.PayloadSemantics Tx where
  data PayloadDependentState Tx mk = NoPayLoadDependentState
    deriving (Show, Eq, Ord, Generic, NoThunks)
    deriving anyclass Serialise

  type PayloadDependentError Tx = ()

  applyPayload NoPayLoadDependentState _tx = Right NoPayLoadDependentState

  getPayloadKeySets = const emptyLedgerTables

data instance Block.CodecConfig TestBlock = TestBlockCodecConfig
  deriving (Show, Generic, NoThunks)

data instance Block.StorageConfig TestBlock = TestBlockStorageConfig
  deriving (Show, Generic, NoThunks)

{-------------------------------------------------------------------------------
  Mempool support
-------------------------------------------------------------------------------}

newtype instance Ledger.GenTx TestBlock = TestBlockGenTx {unGenTx :: Tx}
  deriving stock Generic
  deriving newtype (Show, NoThunks, Eq, Ord, NFData)

newtype instance Ledger.LocalTxMonitorTx TestBlock = TestBlockLocalTxMonitorTx (Ledger.GenTx TestBlock)
  deriving newtype Show

newtype instance Ledger.Validated (Ledger.GenTx TestBlock)
  = ValidatedGenTx (Ledger.GenTx TestBlock)
  deriving stock Generic
  deriving newtype (Show, NoThunks)

newtype instance Ledger.TxId (Ledger.GenTx TestBlock) = TestBlockTxId (Int, Ledger.ByteSize32)
  deriving stock Generic
  deriving newtype (Show, Ord, Eq)
  deriving anyclass NoThunks

instance Ledger.HasTxId (Ledger.GenTx TestBlock) where
  txId (TestBlockGenTx tx) = TestBlockTxId (txNumber tx, txSize tx)

mkGenTx :: Int -> Ledger.ByteSize32 -> Ledger.GenTx TestBlock
mkGenTx anId aSize = TestBlockGenTx $ Tx{txNumber = anId, txSize = aSize, txCanonical = True}

-- | Rectification changes encoded bytes, preserving transaction identity and size,
-- as a ledger can do when correcting a phase-2 validity flag.
mkRectifyingGenTx :: Int -> Ledger.ByteSize32 -> Ledger.GenTx TestBlock
mkRectifyingGenTx anId aSize =
  TestBlockGenTx $ (unGenTx (mkGenTx anId aSize)){txCanonical = False}

instance Ledger.LedgerSupportsMempool TestBlock where
  applyTx _cfg _shouldIntervene _slot gtx st =
    pure
      ( TestBlock.TickedTestLedger $
          convertMapKind $
            TestBlock.getTickedTestLedger
              st
      , ValidatedGenTx (normalize gtx)
      )
   where
    normalize (TestBlockGenTx tx) = TestBlockGenTx tx{txCanonical = True}

  reapplyTx _cfg _slot _gtx gst =
    pure gst

  txForgetValidated (ValidatedGenTx tx) = tx

  validatedTxToLocalTxMonitorTx (ValidatedGenTx tx) = TestBlockLocalTxMonitorTx tx

  getTransactionKeySets _ = emptyLedgerTables

  mkMempoolApplyTxError = Ledger.nothingMkMempoolApplyTxError
  txLeiosMemoizedHashAndBytes (TestBlockGenTx tx) =
    let raw = bytes tx
     in Just (hashLeiosTx (MkLeiosTx raw), byteArrayFromByteString raw)
   where
    bytes t =
      toStrictByteString $
        CBOR.encodeListLen 3
          <> CBOR.encodeInt (txNumber t)
          <> CBOR.encodeWord32 (Ledger.unByteSize32 (txSize t))
          <> CBOR.encodeBool (txCanonical t)
  tickedLedgerMajorProtocolVersionWord16 = Ledger.fixedTickedLedgerMajorProtocolVersionWord16 (Ledger.MkVersionWord16 11)

instance Ledger.TxLimits TestBlock where
  type TxMeasurePhase1 TestBlock = Ledger.IgnoringOverflow Ledger.ByteSize32
  type TxMeasurePhase2 TestBlock = Ledger.TrivialTxMeasurePhase2

  txWireSize = fromIntegral . Ledger.unByteSize32 . txSize . unGenTx
  blockCapacityTxMeasure _cfg _st =
    -- The tests will override this value. By using 1, @computeMempoolCapacity@
    -- can be exactly what each test requests.
    Ledger.TxMeasure (Ledger.IgnoringOverflow $ Ledger.ByteSize32 1) Ledger.TrivialTxMeasurePhase2

  txMeasurePhase1 _cfg _st = pure . Ledger.IgnoringOverflow . txSize . unGenTx
  txMeasurePhase2 _cfg _st _tx = pure Ledger.TrivialTxMeasurePhase2

  type TxEbMeasure TestBlock = Ledger.TxMeasure TestBlock

  txEbMeasure _ = id

  ebCapacityTxMeasure _cfg _st = Measure.zero
  mempoolEbReservation _ = id

{-------------------------------------------------------------------------------
  Ledger support (empty tables)
-------------------------------------------------------------------------------}

type instance Ledger.ApplyTxErr TestBlock = ()

type instance Ledger.TxIn TestBlock = Void
type instance Ledger.TxOut TestBlock = Void

instance Ledger.LedgerTablesAreTrivial Ledger.LedgerState TestBlock where
  convertMapKind (TestBlock.TestLedger x NoPayLoadDependentState) =
    TestBlock.TestLedger x NoPayLoadDependentState
instance Ledger.LedgerTablesAreTrivial (Ticked Ledger.LedgerState) TestBlock where
  convertMapKind (TestBlock.TickedTestLedger x) =
    TestBlock.TickedTestLedger (Ledger.convertMapKind x)

deriving via Void instance IndexedMemPack Ledger.LedgerState TestBlock Void

instance Ledger.HasLedgerTables Ledger.LedgerState TestBlock where
  projectLedgerTables _ = emptyLedgerTables
  withLedgerTables st _ = convertMapKind st

instance Ledger.HasLedgerTables (Ticked Ledger.LedgerState) TestBlock where
  projectLedgerTables _ = emptyLedgerTables
  withLedgerTables st _ = convertMapKind st

instance Ledger.CanStowLedgerTables (Ledger.LedgerState TestBlock) where
  stowLedgerTables = convertMapKind
  unstowLedgerTables = convertMapKind

instance CanUpgradeLedgerTables Ledger.LedgerState TestBlock where
  upgradeTables _ _ = id

instance Ledger.SerializeTablesWithHint Ledger.LedgerState TestBlock where
  decodeTablesWithHint _ = do
    _ <- CBOR.decodeMapLen
    pure (LedgerTables $ ValuesMK Map.empty)
  encodeTablesWithHint _ _ = CBOR.encodeMapLen 0
