{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Queries to the mempool
module Ouroboros.Consensus.Mempool.Query
  ( implGetSnapshotFor

    -- * Time-capped reapplication
  , revalidateUntilTimeout
  , snapshotTxsPerStep
  ) where

import Control.Tracer (traceWith)
import qualified Data.Foldable as Foldable
import qualified Data.Measure as Measure
import Ouroboros.Consensus.Block.Abstract
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.SupportsMempool
import qualified Ouroboros.Consensus.Ledger.Tables.Diff as Diff
import Ouroboros.Consensus.Ledger.Tables.Utils (restrictValues')
import Ouroboros.Consensus.Mempool.API
import Ouroboros.Consensus.Mempool.Impl.Common
import Ouroboros.Consensus.Mempool.TxSeq (TxSeq, TxTicket)
import qualified Ouroboros.Consensus.Mempool.TxSeq as TxSeq
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.TimeBoundedLoop
  ( DoneType (..)
  , StepCount
  , iterateUntilOrTimeout
  )

-- | Get the mempool's transactions reapplied against the given ticked ledger
-- state, partitioned into a ranking block and an endorser block.
--
-- NOTE: the reapplication stops once the transactions fill the given capacities
-- or the time limit runs out, so they may be only a /prefix/ of the mempool's
-- transactions.
implGetSnapshotFor ::
  ( IOLike m
  , LedgerSupportsMempool blk
  , HasTxId (GenTx blk)
  ) =>
  MempoolEnv m blk ->
  -- | Get snapshot for this slot number (usually the current slot)
  SlotNo ->
  -- | The ledger state at which we want the
  -- snapshot, ticked to @slot@.
  TickedLedgerState blk DiffMK ->
  -- | A function that returns values corresponding to the given keys for
  -- the unticked ledger state.
  ReadLedgerTables m blk ->
  -- | The capacities of the ranking block and of the endorser block to fill at
  -- most.
  (TxMeasure blk, TxEbMeasure blk) ->
  -- | The time limit.
  DiffTime ->
  m (TransactionsToForge blk)
implGetSnapshotFor mpEnv@MempoolEnv{mpEnvCapacityOverride, mpEnvLedgerCfg, mpEnvTracer, mpEnvStateVar} slot tickedLedgerSt readTables (blockCapacity, ebCapacity) timeLimit = do
  start <- getMonotonicTime
  (snapshot, cachedOrComputed) <- computeSnapshot
  end <- getMonotonicTime

  traceWith mpEnvTracer $
    TraceGetSnapshotFor
      timeLimit
      slot
      (castHash (getTipHash tickedLedgerSt))
      (end `diffTime` start)
      cachedOrComputed

  let (rankingBlockTxs, rbMeasure, endorserBlockTxs, ebMeasure) =
        snapshotPartitionWithInitialPayload snapshot Nothing blockCapacity ebCapacity
  pure
    TransactionsToForge
      { rankingBlockTxs
      , rankingBlockMeasure = mmTxMeasure rbMeasure
      , endorserBlockTxs
      , endorserBlockMeasure = mmTxEbMeasure ebMeasure
      }
 where
  computeSnapshot = do
    is@IS{isTip, isSlotNo, isTxValues, isLastTicketNo} <-
      atomically $ readSVarSTM mpEnvStateVar
    let sameTip = pointHash isTip == castHash (getTipHash tickedLedgerSt)
    if sameTip && isSlotNo == slot && noDiffs
      then
        -- We are looking for a snapshot exactly for the ledger state we
        -- already have cached, then just return it. The mempool keeps its tip
        -- ticked to the slot after it, so this serves only a block in that
        -- slot. A state with diffs, such as one with an endorser block
        -- applied, is another state on the same tip.
        pure $ (snapshotFromIS is, Nothing)
      else do
        let resolveValues
              | sameTip =
                  -- We are looking for a snapshot at the same state ticked to
                  -- a different slot: every key the mempool's transactions
                  -- need is already cached in 'isTxValues', so just restrict
                  -- the cache to the requested keys.
                  pure . restrictValues' isTxValues
              | otherwise =
                  -- We are looking for a snapshot at a different state, so we
                  -- need to read the values from the LedgerDB.
                  readTables

        let initRevalidateTxsResult =
              RevalidateTxsResult
                (initInternalState mpEnvCapacityOverride isLastTicketNo mpEnvLedgerCfg slot tickedLedgerSt)
                []
        (finalRevalidateTxsResult, stepCount, doneType) <-
          revalidateUntilTimeout
            mpEnv
            timeLimit
            snapshotTxsPerStep
            resolveValues
            filled
            initRevalidateTxsResult
            (TxSeq.toList (isTxs is))

        pure $ (snapshotFromIS . newInternalState $ finalRevalidateTxsResult, Just (stepCount, doneType))

  noDiffs = ltcollapse $ ltmap (\(DiffMK d) -> K2 (Diff.null d)) (projectLedgerTables tickedLedgerSt)

  -- Filled once the endorser block cannot take all the transactions after the
  -- ranking block, as 'snapshotPartitionWithInitialPayload' partitions them.
  filled txs = not (mmTxEbMeasure (TxSeq.toSize afterBlock) Measure.<= ebCapacity)
   where
    (_, afterBlock) = TxSeq.splitAfterTxSizeOn mmTxMeasure txs blockCapacity

-- | How many transactions to reapply in each step between wall-clock checks.
--
-- The time limit is only checked between steps and an in-flight step is never
-- cancelled, so the limit can be overshot by at most one step's duration: the
-- step size bounds the worst-case overshoot. At an assumed 50-100µs per
-- reapplied transaction, 100 transactions keep the maximum overshoot around
-- 5-10ms, an order of magnitude below a time limit of 0.1s.
--
-- The step cannot be made arbitrarily small either: each step pays fixed
-- costs, dominated by one batched LedgerDB read of the step's inputs, which
-- are amortised over the step's transactions. Fewer transactions per step
-- would spend more of the time limit on per-step overhead and fewer
-- transactions would make it into the snapshot.
snapshotTxsPerStep :: Int
snapshotTxsPerStep = 100

-- | Reapply the given transactions against the given ticked ledger state,
-- stopping early once they fill the capacity or the time limit is exceeded.
--
-- Returns the @RevalidateTxsResult blk@ built so far, and whether the loop stopped
-- because all transactions were processed or filled the capacity ('EndReached')
-- or because the time limit ran out ('TimeoutReached').
revalidateUntilTimeout ::
  forall blk m.
  (IOLike m, LedgerSupportsMempool blk, HasTxId (GenTx blk)) =>
  MempoolEnv m blk ->
  -- | Time limit.
  DiffTime ->
  -- | Transactions reapplied per step, bounding the time limit overshoot.
  Int ->
  -- | Read the values for the given keys at the (unticked) base ledger state.
  ReadLedgerTables m blk ->
  -- | Whether the reapplied transactions fill the capacity.
  (TxSeq (MempoolMeasure blk) (ValidatedTxWithDiffs blk) -> Bool) ->
  -- | Revalidate state to step.
  RevalidateTxsResult blk ->
  -- | The transactions to reapply, in ticket order.
  [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)] ->
  m
    ( RevalidateTxsResult blk
    , StepCount
    , DoneType
    )
revalidateUntilTimeout MempoolEnv{mpEnvLedgerCfg, mpEnvCapacityOverride} budget txsPerStep readTables filled revalidateTxsResultBefore txTickets = do
  ((revalidateTxsResultAfter, _remaining), stepCount, done) <-
    iterateUntilOrTimeout
      budget
      (\(rtr, remaining) -> null remaining || filled (isTxs (newInternalState rtr)))
      step
      (revalidateTxsResultBefore, txTickets)
  pure (revalidateTxsResultAfter, stepCount, done)
 where
  step (rtr, remaining) = do
    let (txsForStep, remaining') = splitAt txsPerStep remaining
        IS{isSlotNo, isLastTicketNo} = newInternalState rtr
        keys = Foldable.foldMap' (txKeys . TxSeq.txTicketTx) txsForStep
    values <- readTables keys
    -- Force the reapplication, so the step does the work it is timed for.
    rtr' <-
      evaluate
        =<< revalidateTxsFor'
          (pure . restrictValues' values)
          mpEnvCapacityOverride
          mpEnvLedgerCfg
          isSlotNo
          rtr
          isLastTicketNo
          txsForStep
    pure (rtr', remaining')

-- | The inputs of the transaction.
txKeys :: LedgerSupportsMempool blk => ValidatedTxWithDiffs blk -> LedgerTables blk KeysMK
txKeys = getTransactionKeySets . txForgetValidated . validatedTx
