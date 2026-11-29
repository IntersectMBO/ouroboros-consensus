{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | The mempool's transactions re-applied on the ledger state a block will
-- extend, at the slot it will be forged in.
--
-- A block producer prepares them ahead of a slot it leads, so that forging
-- splits them instead of re-applying the mempool. Preparing only reads the
-- mempool: transactions that do not apply at the slot are left out, but stay
-- in the mempool.
module Ouroboros.Consensus.Mempool.PreparedTxs
  ( PreparedTxs
  , emptyPreparedTxs
  , extendPreparedTxs
  , preparedTxsIsFull
  , preparedTxsLastTicket
  , preparedTxsPartition
  , preparedTxsSize
  ) where

import qualified Data.Foldable as Foldable
import qualified Data.Measure as Measure
import NoThunks.Class (NoThunks, OnlyCheckWhnfNamed (..))
import Ouroboros.Consensus.Block (Proxy (..), SlotNo)
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Ledger.Tables.Utils (rawPrependDiffs)
import Ouroboros.Consensus.Mempool.API
  ( MempoolMeasure (..)
  , TicketNo
  , ValidatedTxWithDiffs (..)
  , zeroTicketNo
  )
import Ouroboros.Consensus.Mempool.Capacity (MempoolSize (..))
import Ouroboros.Consensus.Mempool.Impl.Common (partitionTxSeq)
import Ouroboros.Consensus.Mempool.TxSeq (TxSeq, TxTicket (..))
import qualified Ouroboros.Consensus.Mempool.TxSeq as TxSeq
import Ouroboros.Consensus.Storage.LedgerDB.Forker (ReadOnlyForker (..))

data PreparedTxs blk = PreparedTxs
  { ptConfig :: !(LedgerConfig blk)
  , ptSlot :: !SlotNo
  , ptLedger :: !(TickedLedgerState blk DiffMK)
  -- ^ The ledger state ticked to the slot, with the prepared transactions
  -- applied.
  , ptBlockCapacity :: !(TxMeasure blk)
  -- ^ What the block itself can carry.
  , ptEbCapacity :: !(TxEbMeasure blk)
  -- ^ What the endorser block it announces can carry.
  , ptTxs :: !(TxSeq (MempoolMeasure blk) (Validated (GenTx blk)))
  , ptFill :: !(Fill blk)
  , ptLastTicket :: !TicketNo
  -- ^ The last mempool transaction considered.
  }
  deriving NoThunks via OnlyCheckWhnfNamed "PreparedTxs" (PreparedTxs blk)

-- | How far the prepared transactions fill the block and the endorser block, the
-- way 'partitionTxSeq' splits them: the block takes the longest prefix that
-- fits it, and the endorser block the longest prefix of the rest.
data Fill blk
  = InBlock !(TxMeasure blk)
  | InEb !(TxEbMeasure blk)
  | Full

-- | No transactions prepared yet for forging at a slot on a ledger state ticked to it, for a
-- block that can carry this much itself: nothing if it certifies an endorser
-- block. The endorser block it announces takes the given share of what the
-- protocol allows.
emptyPreparedTxs ::
  forall blk.
  TxLimits blk =>
  LedgerConfig blk ->
  SlotNo ->
  TxMeasure blk ->
  Rational ->
  TickedLedgerState blk DiffMK ->
  PreparedTxs blk
emptyPreparedTxs cfg slot blockCapacity ebCapacityScale st =
  PreparedTxs
    { ptConfig = cfg
    , ptSlot = slot
    , ptLedger = st
    , ptBlockCapacity = blockCapacity
    , ptEbCapacity = scaleEbCapacity (Proxy @blk) ebCapacityScale (ebCapacityTxMeasure cfg st)
    , ptTxs = TxSeq.Empty
    , ptFill = InBlock Measure.zero
    , ptLastTicket = zeroTicketNo
    }

-- | Re-apply, in order, the given transactions not considered yet, leaving out those that do not apply. It re-applies only those that
-- would still fit if all of them applied, so never more than the blocks need.
extendPreparedTxs ::
  forall m blk.
  (Monad m, LedgerSupportsMempool blk) =>
  -- | Reads the transactions' inputs on the ledger state the transactions are prepared on.
  ReadOnlyForker m LedgerState blk ->
  PreparedTxs blk ->
  [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)] ->
  m (PreparedTxs blk)
extendPreparedTxs frk prepared@PreparedTxs{ptConfig, ptSlot, ptLedger, ptTxs, ptFill, ptLastTicket} txs =
  case fitting ptFill [t | t@(TxTicket _ tn _) <- txs, tn > ptLastTicket] of
    ([], fill) -> pure prepared{ptFill = fill}
    (new, _) -> do
      let inputs = [(validatedTx tx, validatedTxDiffs tx, (tn, tz)) | TxTicket tx tn tz <- new]
          keys = Foldable.foldMap' (\(tx, _, _) -> getTransactionKeySets (txForgetValidated tx)) inputs
      values <- roforkerReadTables frk keys
      let ReapplyTxsResult _ applied st' =
            reapplyTxs @blk @Collect ptConfig ptSlot inputs (applyMempoolDiffs values keys ptLedger)
          diffs = Foldable.foldl' rawPrependDiffs (DiffMK mempty) [d | (_, LedgerTables d, _) <- applied]
      pure
        prepared
          { ptLedger =
              st' `withLedgerTables` ltliftA2 rawPrependDiffs (projectLedgerTables ptLedger) (LedgerTables diffs)
          , ptTxs = Foldable.foldl' (TxSeq.:>) ptTxs [TxTicket tx tn tz | (tx, _, (tn, tz)) <- applied]
          , ptFill = Foldable.foldl' (\fill (_, _, (_, tz)) -> maybe Full id (fillWith tz fill)) ptFill applied
          , ptLastTicket = txTicketNo (last new)
          }
 where
  -- The longest prefix that fits, as if all of it applied, and the fill
  -- after it; 'Full' if the first transaction left out does not fit.
  fitting fill = \case
    [] -> ([], fill)
    t@(TxTicket _ _ tz) : ts -> case fillWith tz fill of
      Nothing -> ([], Full)
      Just fill' -> let (more, fill'') = fitting fill' ts in (t : more, fill'')

  fillWith tz = \case
    InBlock used
      | let used' = used `Measure.plus` mmTxMeasure tz
      , used' Measure.<= ptBlockCapacity prepared ->
          Just (InBlock used')
      | otherwise -> fillWith tz (InEb Measure.zero)
    InEb used
      | let used' = used `Measure.plus` mmTxEbMeasure tz
      , used' Measure.<= ptEbCapacity prepared ->
          Just (InEb used')
      | otherwise -> Nothing
    Full -> Nothing

-- | Split the prepared transactions into the transactions for the block and for the endorser
-- block it announces, with their measures.
preparedTxsPartition ::
  TxLimits blk =>
  PreparedTxs blk ->
  ( [Validated (GenTx blk)]
  , MempoolMeasure blk
  , [Validated (GenTx blk)]
  , MempoolMeasure blk
  )
preparedTxsPartition PreparedTxs{ptBlockCapacity, ptEbCapacity, ptTxs} =
  (toTxs inBlock, TxSeq.toSize inBlock, toTxs inEb, TxSeq.toSize inEb)
 where
  (inBlock, inEb, _) = partitionTxSeq Nothing ptBlockCapacity ptEbCapacity ptTxs
  toTxs = map txTicketTx . TxSeq.toList

preparedTxsIsFull :: PreparedTxs blk -> Bool
preparedTxsIsFull prepared = case ptFill prepared of
  Full -> True
  _ -> False

preparedTxsLastTicket :: PreparedTxs blk -> TicketNo
preparedTxsLastTicket = ptLastTicket

preparedTxsSize :: TxLimits blk => PreparedTxs blk -> MempoolSize
preparedTxsSize PreparedTxs{ptTxs} =
  MempoolSize
    { msNumTxs = fromIntegral (length ptTxs)
    , msNumBytes = txMeasureByteSize (mmTxMeasure (TxSeq.toSize ptTxs))
    }
