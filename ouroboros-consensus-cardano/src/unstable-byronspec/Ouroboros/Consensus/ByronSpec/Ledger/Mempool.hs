{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Ouroboros.Consensus.ByronSpec.Ledger.Mempool
  ( -- * Type family instances
    GenTx (..)
  , LocalTxMonitorTx (..)
  , Validated (..)
  ) where

import Codec.Serialise
import qualified Data.Measure as Measure
import GHC.Generics (Generic)
import NoThunks.Class (AllowThunk (..), NoThunks)
import Ouroboros.Consensus.ByronSpec.Ledger.Block
import Ouroboros.Consensus.ByronSpec.Ledger.GenTx
  ( ByronSpecGenTx (..)
  , ByronSpecGenTxErr (..)
  )
import qualified Ouroboros.Consensus.ByronSpec.Ledger.GenTx as GenTx
import Ouroboros.Consensus.ByronSpec.Ledger.Ledger
import Ouroboros.Consensus.ByronSpec.Ledger.Orphans ()
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Ledger.Tables.Utils

newtype instance GenTx ByronSpecBlock = ByronSpecGenTx
  { unByronSpecGenTx :: ByronSpecGenTx
  }
  deriving stock (Show, Generic)
  deriving anyclass Serialise
  deriving NoThunks via AllowThunk (GenTx ByronSpecBlock)

newtype instance LocalTxMonitorTx ByronSpecBlock = ByronSpecLocalTxMonitorTx (GenTx ByronSpecBlock)
  deriving stock Show

newtype instance Validated (GenTx ByronSpecBlock) = ValidatedByronSpecGenTx
  { forgetValidatedByronSpecGenTx :: GenTx ByronSpecBlock
  }
  deriving stock (Show, Generic)
  deriving anyclass NoThunks

type instance ApplyTxErr ByronSpecBlock = ByronSpecGenTxErr

instance LedgerSupportsMempool ByronSpecBlock where
  applyTx cfg _wti _slot tx (TickedByronSpecLedgerState tip st) =
    fmap
      ( \st' ->
          ( TickedByronSpecLedgerState tip st'
          , ValidatedByronSpecGenTx tx
          )
      )
      $ GenTx.apply cfg (unByronSpecGenTx tx) st

  -- Byron spec doesn't have multiple validation modes
  reapplyTx cfg slot vtx st =
    applyDiffs st . fst
      <$> applyTx cfg DoNotIntervene slot (forgetValidatedByronSpecGenTx vtx) st

  txForgetValidated = forgetValidatedByronSpecGenTx

  validatedTxToLocalTxMonitorTx = ByronSpecLocalTxMonitorTx . forgetValidatedByronSpecGenTx

  getTransactionKeySets _ = emptyLedgerTables

  mkMempoolApplyTxError = nothingMkMempoolApplyTxError
  txLeiosMemoizedHashAndBytes = nothingTxLeiosMemoizedHashAndBytes
  tickedLedgerMajorProtocolVersionWord16 = fixedTickedLedgerMajorProtocolVersionWord16 minBound

instance TxLimits ByronSpecBlock where
  type TxMeasurePhase1 ByronSpecBlock = IgnoringOverflow ByteSize32
  type TxMeasurePhase2 ByronSpecBlock = TrivialTxMeasurePhase2

  -- Dummy values, as these are not used in practice.
  txWireSize = const . fromIntegral $ (0 :: Int)
  blockCapacityTxMeasure _cfg _st = TxMeasure (IgnoringOverflow $ ByteSize32 1) TrivialTxMeasurePhase2

  txMeasurePhase1 _cfg _st _tx = pure $ IgnoringOverflow $ ByteSize32 0
  txMeasurePhase2 _cfg _st _tx = pure TrivialTxMeasurePhase2

  type TxEbMeasure ByronSpecBlock = TxMeasure ByronSpecBlock

  txEbMeasure _ = id

  ebCapacityTxMeasure _scale _cfg _st = Measure.zero
  mempoolEbReservation _ = id
