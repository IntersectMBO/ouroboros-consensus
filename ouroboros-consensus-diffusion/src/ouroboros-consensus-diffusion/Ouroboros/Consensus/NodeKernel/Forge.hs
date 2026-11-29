{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Run one leadership check and, if we are leader, forge and adopt a block,
-- and prepare a block ahead of a slot the node leads.
--
-- These run in each forge-credentials thread of
-- 'Ouroboros.Consensus.NodeKernel.forkBlockForging'.
module Ouroboros.Consensus.NodeKernel.Forge
  ( forge
  , firstLeadingSlot
  , prepareBlock
  , PreparedBlock
  ) where

import Cardano.Crypto.Leios (LeiosCert)
import Control.Monad
import Control.Monad.Except
import Control.Tracer
import qualified Data.Foldable as Foldable
import Data.List (find)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Maybe.Strict (StrictMaybe, maybeToStrictMaybe)
import qualified Data.Measure as Measure
import Data.Proxy
import Ouroboros.Consensus.Block hiding (blockMatchesHeader)
import qualified Ouroboros.Consensus.Block as Block
import Ouroboros.Consensus.BlockchainTime (BlockchainTime, slotBegun)
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Forecast
import Ouroboros.Consensus.HeaderValidation
  ( BasicEnvelopeValidation (..)
  , HeaderState (..)
  , headerStateChainDep
  )
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Ledger.SupportsProtocol
import Ouroboros.Consensus.Ledger.Tables.Utils
  ( forgetLedgerTables
  , prependDiffs
  , rawPrependDiffs
  )
import Ouroboros.Consensus.Leios.Protocol
  ( CertRbInfo (..)
  , LeiosAnnouncement (..)
  , LeiosLedgerView (..)
  , LeiosProtocol (getLeiosLedgerView, leiosAnnouncementToCertify)
  , NotCertifiable (..)
  , WhyNotCertifiable (..)
  )
import Ouroboros.Consensus.Leios.Types
  ( ForgedEndorserBlock (..)
  , LeiosPoint (..)
  , SerialisedEndorserBlock (..)
  )
import Ouroboros.Consensus.Mempool
import Ouroboros.Consensus.Mempool.API (MempoolMeasure (..), ValidatedTxWithDiffs (..))
import Ouroboros.Consensus.Mempool.TxSeq (TxTicket (..))
import Ouroboros.Consensus.Node.Run
import Ouroboros.Consensus.Node.Tracers
import Ouroboros.Consensus.Protocol.Abstract
import Ouroboros.Consensus.Storage.ChainDB.API
  ( AddBlockResult (..)
  , ChainDB
  )
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import qualified Ouroboros.Consensus.Storage.ChainDB.API.Types.InvalidBlockPunishment as InvalidBlockPunishment
import Ouroboros.Consensus.Storage.LedgerDB
import qualified Ouroboros.Consensus.Storage.LedgerDB as LedgerDB
import Ouroboros.Consensus.Storage.LeiosDB.API
  ( LeiosDbHandle
  , LeiosDbReader (..)
  , withReader
  )
import Ouroboros.Consensus.Util (whenJust)
import Ouroboros.Consensus.Util.EarlyExit
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.Orphans ()
import Ouroboros.Consensus.Util.STM
import Ouroboros.Network.AnchoredFragment
  ( AnchoredFragment
  , AnchoredSeq (..)
  )
import qualified Ouroboros.Network.AnchoredFragment as AF
import Ouroboros.Network.Protocol.LocalStateQuery.Type (Target (..))

forge ::
  forall m blk.
  (IOLike m, RunNode blk) =>
  Tracer m (TraceLabelCreds (TraceForgeEvent blk)) ->
  Tracer m (TraceLabelCreds (ForgeStateInfo blk)) ->
  TopLevelConfig blk ->
  ChainDB m blk ->
  Mempool m blk ->
  BlockForging m blk ->
  -- | 'forge' calls this function after 'forgeBlock' and before adding the
  -- block to the ChainDB. The arguments are the header of the forged ranking
  -- block, the Leios part of the ledger view at its slot, and the endorser
  -- block that it announces.
  (Header blk -> StrictMaybe LeiosLedgerView -> ForgedEndorserBlock -> m ()) ->
  SlotNo ->
  -- | The block that 'prepareBlock' prepared for the slot, if any.
  Maybe (PreparedBlock blk) ->
  WithEarlyExit m ()
forge forgeEventTracer forgeStateInfoTracer cfg chainDB mempool blockForging onForgedLeiosEb currentSlot mPrepared = do
  let trace :: TraceForgeEvent blk -> WithEarlyExit m ()
      trace =
        lift
          . traceWith forgeEventTracer
          . TraceLabelCreds (forgeLabel blockForging)

  trace $ TraceStartLeadershipCheck currentSlot

  -- Figure out which block to connect to
  --
  -- Normally this will be the current block at the tip, but it may be the
  -- /previous/ block, if there were multiple slot leaders
  BlockContext{bcBlockNo, bcPrevPoint} <- do
    eBlkCtx <-
      lift $
        atomically $
          mkCurrentBlockContext currentSlot
            <$> ChainDB.getCurrentChain chainDB
    case eBlkCtx of
      Right blkCtx -> return blkCtx
      Left failure -> do
        trace failure
        exitEarly

  trace $ TraceBlockContext currentSlot bcBlockNo bcPrevPoint

  -- Get forker corresponding to bcPrevPoint
  --
  -- This might fail if, in between choosing 'bcPrevPoint' and this call to
  -- 'ChainDB.withReadOnlyForkerAtPoint', we switched to a fork where 'bcPrevPoint'
  -- is no longer on our chain. When that happens, we simply give up on the
  -- chance to produce a block.
  (fbArgs, selectedTxs, forgingOnTopOf, leiosView, certifiedBy) <-
    ChainDB.withReadOnlyForkerAtPoint chainDB (SpecificPoint bcPrevPoint) $ \case
      Left _ -> do
        trace $ TraceNoLedgerState currentSlot bcPrevPoint
        exitEarly
      Right forker -> do
        unticked <- lift $ atomically $ LedgerDB.roforkerGetLedgerState forker

        trace $ TraceLedgerState currentSlot bcPrevPoint

        -- We require the ticked ledger view in order to construct the ticked
        -- 'ChainDepState'.
        ledgerView <-
          case runExcept $
            forecastFor
              ( ledgerViewForecastAt
                  (configLedger cfg)
                  (ledgerState unticked)
              )
              currentSlot of
            Left err -> do
              -- There are so many empty slots between the tip of our chain and the
              -- current slot that we cannot get a ledger view anymore. In
              -- principle, this is no problem; we can still produce a block (we use
              -- the ticked ledger state). However, we probably don't /want/ to
              -- produce a block in this case; we are most likely missing blocks
              -- on our chain.
              trace $ TraceNoLedgerView currentSlot err
              exitEarly
            Right lv ->
              return lv

        trace $ TraceLedgerView currentSlot

        -- Tick the 'ChainDepState' for the 'SlotNo' we're producing a block for. We
        -- only need the ticked 'ChainDepState' to check whether we're a leader.
        -- This is much cheaper than ticking the entire 'ExtLedgerState'.
        let tickedChainDepState :: Ticked (ChainDepState (BlockProtocol blk))
            tickedChainDepState =
              tickChainDepState
                (configConsensus cfg)
                ledgerView
                currentSlot
                (headerStateChainDep (headerState unticked))

        -- Check if we are the leader
        proof <- do
          shouldForge <-
            lift $
              checkShouldForge
                blockForging
                ( contramap
                    (TraceLabelCreds (forgeLabel blockForging))
                    forgeStateInfoTracer
                )
                cfg
                currentSlot
                tickedChainDepState
          case shouldForge of
            ForgeStateUpdateError err -> do
              trace $ TraceForgeStateUpdateError currentSlot err
              exitEarly
            CannotForge cannotForge -> do
              trace $ TraceNodeCannotForge currentSlot cannotForge
              exitEarly
            NotLeader -> do
              trace $ TraceNodeNotLeader currentSlot
              exitEarly
            ShouldForge p -> return p

        -- At this point we have established that we are indeed slot leader
        trace $ TraceNodeIsLeader currentSlot

        (tickedLedgerState, leiosCertified, selectedTxs) <- case mPrepared of
          -- Prepared for this slot on the block's predecessor, the block is
          -- forged as it stands: nothing is re-applied.
          Just PreparedBlock{preparedSlot, preparedPrevPoint, preparedLedgerState, preparedCert, preparedTxs}
            | preparedSlot == currentSlot
            , preparedPrevPoint == bcPrevPoint -> do
                trace $ TraceForgePrepared currentSlot
                pure (preparedLedgerState, preparedCert, preparedTxs)
          -- Unprepared, the block takes only the transactions it carries
          -- itself, and it certifies and announces nothing.
          _ -> do
            trace $ TraceForgeUnprepared currentSlot

            -- Tick the ledger state for the 'SlotNo' we're producing a block for
            let tickedLedgerState :: Ticked LedgerState blk DiffMK
                tickedLedgerState =
                  applyChainTick
                    OmitLedgerEvents
                    (configLedger cfg)
                    currentSlot
                    (ledgerState unticked)

            _ <- evaluate tickedLedgerState
            trace $ TraceForgeTickedLedgerState currentSlot bcPrevPoint

            -- Get a snapshot of the mempool that is consistent with the ledger
            --
            -- NOTE: It is possible that due to adoption of new blocks the
            -- /current/ ledger will have changed. This doesn't matter: we will
            -- produce a block that fits onto the ledger we got above; if the
            -- ledger in the meantime changes, the block we produce here may or
            -- may not be adopted, but it won't be invalid.
            (mempoolHash, mempoolSlotNo) <- lift $ atomically $ do
              snap <- getSnapshot mempool -- only used for its tip-like information
              pure (castHash $ snapshotStateHash snap, snapshotSlotNo snap)

            _ <- evaluate mempoolHash

            trace $ TraceForgingMempoolSnapshot currentSlot bcPrevPoint mempoolHash mempoolSlotNo

            mempoolSnapshot <-
              lift $
                getSnapshotFor
                  mempool
                  currentSlot
                  tickedLedgerState
                  (roforkerReadTables forker)

            let (txs, txsMeasure, _, _) =
                  snapshotPartitionWithInitialPayload
                    mempoolSnapshot
                    Nothing -- NOTE: no Peras cert to include for now
                    (blockCapacityTxMeasure (configLedger cfg) tickedLedgerState)
                    Measure.zero
            -- NB respect the capacity of the ledger state we're extending,
            -- which is /not/ 'snapshotLedgerState'

            _ <- evaluate (length txs)

            pure
              ( forgetLedgerTables tickedLedgerState
              , Nothing
              , noTransactionsToForge
                  { rankingBlockTxs = txs
                  , rankingBlockMeasure = txsMeasure
                  , forgingMempoolSize = snapshotMempoolSize mempoolSnapshot
                  }
              )
        let leiosCert = fst <$> leiosCertified
            fbArgs =
              Block.ForgeBlockArgs
                { Block.fbConfig = cfg
                , Block.fbCurrentBlockNo = bcBlockNo
                , Block.fbCurrentSlotNo = currentSlot
                , Block.fbPerasCert = Nothing -- No PerasCert for now
                , Block.fbCurrentTickedLedgerState = tickedLedgerState
                , Block.fbTxs = rankingBlockTxs selectedTxs
                , Block.fbEbTxs = endorserBlockTxs selectedTxs
                , Block.fbIsLeader = proof
                , Block.fbLeiosCert = leiosCert
                }
        pure
          ( fbArgs
          , selectedTxs
          , ledgerTipPoint (ledgerState unticked)
          , maybeToStrictMaybe $
              getLeiosLedgerView (Proxy @(BlockProtocol blk)) ledgerView
          , snd <$> leiosCertified
          )

  -- Actually produce the block
  forgeRes <- lift $ Block.forgeBlock blockForging fbArgs

  lift $
    whenJust
      (Block.endorserBlock forgeRes)
      (onForgedLeiosEb (getHeader (Block.rankingBlock forgeRes)) leiosView)

  trace $
    TraceForgedBlock
      currentSlot
      forgingOnTopOf
      (Block.rankingBlock forgeRes)
      (forgingMempoolSize selectedTxs)
      (rankingBlockMeasure selectedTxs)

  whenJust certifiedBy $ \(announcingPoint, announcement) ->
    trace $
      TraceForgedCertifyingBlock
        currentSlot
        (blockHash (Block.rankingBlock forgeRes))
        announcingPoint
        (announcementEbHash announcement)

  whenJust (Block.endorserBlock forgeRes) $ \eb ->
    trace $
      TraceForgedEndorserBlock
        currentSlot
        (blockHash (Block.rankingBlock forgeRes))
        (forgedEbBody eb)
        (endorserBlockMeasure selectedTxs)

  -- Add the block to the chain DB
  let newBlock = Block.rankingBlock forgeRes
      txs = fbTxs fbArgs
      -- What checking the block's Leios certificate takes, if it contains one
      certRb =
        MkCertRbInfo
          <$> maybeToStrictMaybe (withOriginToMaybe (pointSlot forgingOnTopOf))
          <*> maybeToStrictMaybe (snd <$> certifiedBy)
          <*> leiosView
      noPunish = InvalidBlockPunishment.noPunishment -- no way to punish yourself
      -- Make sure that if an async exception is thrown while a block is
      -- added to the chain db, we will remove txs from the mempool.

  -- 'addBlockAsync' is a non-blocking action, so `mask_` would suffice,
  -- but the finalizer is a blocking operation, hence we need to use
  -- 'uninterruptibleMask_' to make sure that async exceptions do not
  -- interrupt it.
  uninterruptibleMask_ $ do
    result <-
      lift $
        ChainDB.addBlockAsync chainDB noPunish certRb newBlock
    -- Block until we have processed the block
    mbCurTip <- lift $ atomically $ ChainDB.blockProcessed result

    -- Check whether we adopted our block
    when (mbCurTip /= SuccesfullyAddedBlock (blockPoint newBlock)) $ do
      isInvalid <-
        lift $
          atomically $
            ($ blockHash newBlock) . forgetFingerprint
              <$> ChainDB.getIsInvalidBlock chainDB
      case isInvalid of
        Nothing ->
          trace $ TraceDidntAdoptBlock currentSlot newBlock
        Just reason -> do
          trace $ TraceForgedInvalidBlock currentSlot newBlock reason
          -- We just produced a block that is invalid according to the
          -- ledger in the ChainDB, while the mempool said it is valid.
          -- There is an inconsistency between the two!
          --
          -- Remove all the transactions in that block, otherwise we'll
          -- run the risk of forging the same invalid block again. This
          -- means that we'll throw away some good transactions in the
          -- process.
          whenJust
            (NE.nonEmpty (map (txId . txForgetValidated) txs))
            (lift . removeTxsEvenIfValid mempool)
      exitEarly

    -- We successfully produced /and/ adopted a block
    --
    -- NOTE: we are tracing the transactions we retrieved from the Mempool,
    -- not the transactions actually /in the block/.
    -- The transactions in the block should be a prefix of the transactions
    -- in the mempool. If this is not the case, this is a bug.
    -- Unfortunately, we can't
    -- assert this here because the ability to extract transactions from a
    -- block is not implementable by all blocks, e.g., @DualBlock@.
    trace $ TraceAdoptedBlock currentSlot newBlock txs

-- | The first slot from the first to the last given one that the node leads,
-- by the ledger view forecast from the current ledger state.
firstLeadingSlot ::
  (IOLike m, RunNode blk) =>
  TopLevelConfig blk ->
  ChainDB m blk ->
  BlockForging m blk ->
  SlotNo ->
  SlotNo ->
  m (Maybe SlotNo)
firstLeadingSlot cfg chainDB blockForging from to = do
  st <- atomically $ ChainDB.getCurrentLedger chainDB
  let forecast = ledgerViewForecastAt (configLedger cfg) (ledgerState st)
      leads slot = case runExcept $ forecastFor forecast slot of
        Left _ -> False
        Right ledgerView ->
          isJust $
            checkIsLeader
              (configConsensus cfg)
              (canBeLeader blockForging)
              slot
              (tickChainDepState (configConsensus cfg) ledgerView slot (headerStateChainDep (headerState st)))
  pure $ find leads [from .. to]

-- | A block prepared for a slot that the node leads: what forging in that slot
-- takes from preparation.
data PreparedBlock blk = PreparedBlock
  { preparedSlot :: !SlotNo
  , preparedPrevPoint :: !(Point blk)
  -- ^ The tip that the block extends.
  , preparedLedgerState :: !(TickedLedgerState blk EmptyMK)
  -- ^ The tip ticked to the slot.
  , preparedCert :: !(Maybe (LeiosCert, (RealPoint blk, LeiosAnnouncement)))
  -- ^ The certificate that the block contains, with the point of the block
  -- that announced the certified endorser block and its announcement.
  , preparedTxs :: !(TransactionsToForge blk)
  -- ^ The transactions of the block and of the endorser block it announces.
  }

-- | Prepare a block for the slot on the tip until the slot begins, starting
-- over whenever the tip changes. See Note [Preparing until the slot begins].
--
-- On the tip, it decides whether the block certifies the endorser block that
-- the tip announced. A block that does not takes the mempool's transactions,
-- re-applied on the tip a chunk at a time, until it is full, and the endorser
-- block it announces is built from the transactions after them. A certifying
-- block carries no transactions of its own, and the endorser block it
-- announces is built from those that re-apply after the certified closure.
prepareBlock ::
  forall m blk.
  (IOLike m, RunNode blk) =>
  Tracer m (TraceLabelCreds (TraceForgeEvent blk)) ->
  TopLevelConfig blk ->
  BlockchainTime m ->
  ChainDB m blk ->
  LeiosDbHandle m ->
  Mempool m blk ->
  BlockForging m blk ->
  -- | The Leios certificate that the block contains, if any. The arguments are
  -- the point of the tip and the announcement in its header.
  (RealPoint blk -> LeiosAnnouncement -> m (Maybe LeiosCert)) ->
  -- | The share of the protocol's endorser-block capacity to forge with.
  STM m Rational ->
  SlotNo ->
  m (Maybe (PreparedBlock blk))
prepareBlock forgeEventTracer cfg btime chainDB leiosDb mempool blockForging getLeiosCert readEbCapacityScale slot = prepare
 where
  lcfg = configLedger cfg

  trace = traceWith forgeEventTracer . TraceLabelCreds (forgeLabel blockForging)

  prepare =
    runExceptT (withForkerOnTip (runExceptT . prepareOn) >>= liftEither) >>= \case
      Left TipChanged -> prepare
      Left SlotBegun -> pure Nothing
      Right prepared -> pure (Just prepared)

  -- With a forker on the tip. Without one the tip changed.
  withForkerOnTip k =
    ExceptT
      . fmap (maybe (Left TipChanged) Right)
      . withEarlyExit
      . ChainDB.withReadOnlyForkerAtPoint chainDB VolatileTip
      $ \case
        Left _ -> exitEarly
        Right forker -> lift $ k forker

  -- What was prepared on the tip of the forker when the slot begins.
  prepareOn forker = do
    unticked <- lift . atomically $ LedgerDB.roforkerGetLedgerState forker
    ebCapacityScale <- lift $ atomically readEbCapacityScale
    let tip = castPoint (ledgerTipPoint (ledgerState unticked))
        ticked = applyChainTick OmitLedgerEvents lcfg slot (ledgerState unticked)
        block cert = PreparedBlock slot tip (forgetLedgerTables ticked) cert noTransactionsToForge
    ledgerView <-
      either (const $ lift (atomically (untilInterrupted tip)) >>= throwError) pure $
        runExcept $
          forecastFor (ledgerViewForecastAt lcfg (ledgerState unticked)) slot
    let tickedChainDepState =
          tickChainDepState (configConsensus cfg) ledgerView slot (headerStateChainDep (headerState unticked))
    cert <- lift $ case certifiableTip cfg slot tip tickedChainDepState of
      Left notCertifiable -> do
        trace $ TraceForgeNotCertifiable slot notCertifiable
        pure Nothing
      Right (announcingPoint, announcement) ->
        fmap (\c -> (c, (announcingPoint, announcement)))
          <$> getLeiosCert announcingPoint announcement
    case cert of
      Nothing -> fill ebCapacityScale tip forker (block Nothing) ticked zeroTicketNo
      Just (_, (RealPoint announcingSlot _, announcement)) ->
        lift
          ( race
              (atomically (untilInterrupted tip))
              (withClosure forker unticked (MkLeiosPoint announcingSlot (announcementEbHash announcement)))
          )
          >>= \case
            Left interrupted -> stop (block cert) interrupted
            -- Without the closure, the block announces no endorser block.
            Right Nothing -> lift (atomically (untilInterrupted tip)) >>= stop (block cert)
            Right (Just st) -> keep ebCapacityScale tip forker (block cert) st st [] zeroTicketNo

  -- Take in the mempool's transactions after the last one considered, a chunk
  -- at a time, re-applied on the ledger state after the block's transactions
  -- so far, until the block is full. Then build the endorser block from the
  -- transactions after them. The chunk in hand when the slot begins is
  -- finished.
  fill ebCapacityScale tip forker block st lastTicket =
    lift (atomically ((Left <$> untilInterrupted tip) `orElse` (Right <$> nextChunk)))
      >>= \case
        Left interrupted -> stop block interrupted
        Right (txs, size) -> case fitting (rankingBlockMeasure (preparedTxs block)) txs of
          [] -> do
            after <- lift . atomically $ (`snapshotTxsWithDiffsAfter` lastTicket) <$> getSnapshot mempool
            buildEb tip forker block st (withinEbCapacity ebCapacityScale st [] after)
          chunk -> do
            (kept, st') <- lift $ reapply forker st chunk
            let selected = preparedTxs block
            fill
              ebCapacityScale
              tip
              forker
              block
                { preparedTxs =
                    selected
                      { rankingBlockTxs = rankingBlockTxs selected ++ map (validatedTx . txTicketTx) kept
                      , rankingBlockMeasure =
                          Foldable.foldl' Measure.plus (rankingBlockMeasure selected) (map txTicketSize kept)
                      , forgingMempoolSize = size
                      }
                }
              st'
              (txTicketNo (last chunk))
   where
    nextChunk = do
      snapshot <- getSnapshot mempool
      case snapshotTxsWithDiffsAfter snapshot lastTicket of
        [] -> retry
        txs -> pure (take chunkSize txs, snapshotMempoolSize snapshot)

    -- The longest prefix that fits the block, as if all of it applied.
    fitting used = \case
      tx : txs
        | let used' = used `Measure.plus` txTicketSize tx
        , mmTxMeasure used' Measure.<= capacity ->
            tx : fitting used' txs
      _ -> []

    capacity = blockCapacityTxMeasure lcfg st

  -- Keep the mempool's transactions after the last one considered that re-apply
  -- on the ledger state after the certified closure, a chunk at a time, until
  -- they fill the endorser block. Then build it from them on that state. Those
  -- that the closure holds or conflicts with no longer apply, so they do not go
  -- to the builder.
  --
  -- TODO The ledger's builder may take in the mempool's transactions itself,
  -- leaving out those that do not apply, once it can add to its UTxO.
  keep ebCapacityScale tip forker block closure st kept lastTicket =
    lift (atomically ((Left <$> untilInterrupted tip) `orElse` (Right <$> getSnapshot mempool)))
      >>= \case
        Left interrupted -> stop block interrupted
        Right snapshot ->
          case withinEbCapacity
            ebCapacityScale
            closure
            kept
            (take chunkSize (snapshotTxsWithDiffsAfter snapshot lastTicket)) of
            [] ->
              buildEb
                tip
                forker
                block{preparedTxs = (preparedTxs block){forgingMempoolSize = snapshotMempoolSize snapshot}}
                closure
                kept
            chunk -> do
              (kept', st') <- lift $ reapply forker st chunk
              keep ebCapacityScale tip forker block closure st' (kept ++ kept') (txTicketNo (last chunk))

  -- Re-apply the transactions on the ledger state, keeping those that apply,
  -- with the ledger state after them.
  reapply forker st txs = do
    let inputs = [(validatedTx tx, validatedTxDiffs tx, ticket) | ticket@(TxTicket tx _ _) <- txs]
        keys = Foldable.foldMap' (\(tx, _, _) -> getTransactionKeySets (txForgetValidated tx)) inputs
    values <- LedgerDB.roforkerReadTables forker keys
    let ReapplyTxsResult _ applied st' =
          reapplyTxs @blk @Collect lcfg slot inputs (applyMempoolDiffs values keys st)
        diffs = Foldable.foldl' rawPrependDiffs (DiffMK mempty) [d | (_, LedgerTables d, _) <- applied]
    pure
      ( [ticket | (_, _, ticket) <- applied]
      , st' `withLedgerTables` ltliftA2 rawPrependDiffs (projectLedgerTables st) (LedgerTables diffs)
      )

  -- The longest prefix of the transactions that the endorser block on the
  -- ledger state holds, after the given ones, by the mempool's measure, so
  -- that no more inputs are read, and transactions tried, than the builder
  -- could add. It holds the given share of what the protocol allows.
  withinEbCapacity ::
    Rational ->
    Ticked LedgerState blk DiffMK ->
    [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)] ->
    [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)] ->
    [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)]
  withinEbCapacity ebCapacityScale st taken =
    go (Foldable.foldl' Measure.plus Measure.zero (map (mmTxEbMeasure . txTicketSize) taken))
   where
    go used = \case
      tx : txs
        | let used' = used `Measure.plus` mmTxEbMeasure (txTicketSize tx)
        , used' Measure.<= scaleEbCapacity (Proxy @blk) ebCapacityScale (ebCapacityTxMeasure lcfg st) ->
            tx : go used' txs
      _ -> []

  -- Build the endorser block from the transactions, on the ledger state. The
  -- transaction in hand when the slot begins is finished.
  --
  -- TODO The inputs of all the transactions are read at once, as the builder
  -- takes in no more once started: transactions that arrive later miss the
  -- endorser block. Take them in once the ledger's builder can add to its UTxO.
  buildEb tip forker block st candidates = do
    let keys =
          Foldable.foldMap' (getTransactionKeySets . txForgetValidated . validatedTx . txTicketTx) candidates
    values <- lift $ LedgerDB.roforkerReadTables forker keys
    start <- lift getMonotonicTime
    MkBuildResult{buildTxs} <-
      lift $
        buildEndorserBlock
          lcfg
          (onEbTxTried tip)
          (map (validatedTx . txTicketTx) candidates)
          (applyMempoolDiffs values keys st)
    end <- lift getMonotonicTime
    lift . trace $ TraceForgeEbBuilt slot (length buildTxs) (end `diffTime` start)
    let selected = preparedTxs block
        block' =
          block
            { preparedTxs =
                selected
                  { endorserBlockTxs = buildTxs
                  , endorserBlockMeasure =
                      Foldable.foldl' Measure.plus Measure.zero (map txTicketSize (inOrder buildTxs candidates))
                  }
            }
    lift (atomically (untilInterrupted tip)) >>= stop block'
   where
    -- The tickets of the added transactions, which are in the order of the
    -- candidates.
    inOrder (added : rest) (candidate : candidates')
      | idOf added == idOf (validatedTx (txTicketTx candidate)) = candidate : inOrder rest candidates'
      | otherwise = inOrder (added : rest) candidates'
    inOrder _ _ = []

    idOf = txId . txForgetValidated

  -- Go on building the endorser block unless preparing is interrupted.
  onEbTxTried tip tx = do
    trace $ TraceForgeEbTxTried slot tx
    atomically $
      (StopValidating <$ untilInterrupted tip) `orElse` pure ContinueValidating

  -- The ledger state with the closure of the endorser block at the point
  -- applied, ticked to the slot, if the node holds the closure.
  withClosure forker unticked point = do
    mClosure <- withReader leiosDb $ \reader ->
      liftA2 MkSerialisedEndorserBlock
        <$> lookupEbBody reader point
        <*> lookupEbClosure reader point
    case mClosure of
      Nothing -> pure Nothing
      Just closure ->
        applyEndorserBlock lcfg (LedgerDB.roforkerReadTables forker) closure (ledgerState unticked) >>= \case
          Left _ -> pure Nothing
          Right (st, _totals) ->
            pure . Just . prependDiffs st $
              applyChainTick OmitLedgerEvents lcfg slot (forgetLedgerTables st)

  -- What was prepared, when preparing on the tip is interrupted.
  stop block = \case
    SlotBegun -> pure block
    TipChanged -> throwError TipChanged

  -- Wait until preparing on the tip is interrupted.
  untilInterrupted tip =
    (SlotBegun <$ slotBegun btime slot)
      `orElse` ( ChainDB.getTipPoint chainDB >>= \tip' ->
                   if tip' /= tip then pure TipChanged else retry
               )

  -- How many transactions preparing takes in at a time, so that it is ready
  -- in part when the slot begins.
  chunkSize = 256

-- Note [Preparing until the slot begins]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- Preparing a block ends when its slot begins, and the work in hand then is
-- finished before forging: the chunk of transactions being re-applied, or the
-- transaction the endorser block's builder is trying. Either takes a small
-- fraction of a slot, so the block is still forged early in its slot.

-- | Why preparing a block on a tip stops.
data Interrupted
  = -- | The slot began: what was prepared so far is forged.
    SlotBegun
  | -- | The tip changed: preparing starts over on the new tip.
    TipChanged

-- | The announcement that a block in this slot on top of this point may
-- certify, with the point of the block that announced it, or why it may
-- certify none.
--
-- It asks 'leiosAnnouncementToCertify', so that the forger applies the same
-- rule as header validation, on the same ticked state.
certifiableTip ::
  RunNode blk =>
  TopLevelConfig blk ->
  SlotNo ->
  Point blk ->
  Ticked (ChainDepState (BlockProtocol blk)) ->
  Either NotCertifiable (RealPoint blk, LeiosAnnouncement)
certifiableTip cfg currentSlot prevPoint tickedChainDepState = do
  announcement <-
    leiosAnnouncementToCertify (configConsensus cfg) currentSlot tickedChainDepState
  case prevPoint of
    BlockPoint announcingSlot announcingHash ->
      Right (RealPoint announcingSlot announcingHash, announcement)
    -- The chain-dependent state at genesis holds no announcement.
    GenesisPoint -> Left $ NoCertifiableAnnouncement NothingAnnounced

-- | Context required to forge a block
data BlockContext blk = BlockContext
  { bcBlockNo :: !BlockNo
  -- ^ the block number of the block to be forged
  , bcPrevPoint :: !(Point blk)
  -- ^ the point of /the predecessor of/ the block
  --
  -- Note that a block/header stores the hash of its predecessor but not the
  -- slot.
  }

-- | Create the 'BlockContext' from the header of the previous block
blockContextFromPrevHeader ::
  HasHeader (Header blk) =>
  Header blk -> BlockContext blk
blockContextFromPrevHeader hdr =
  -- Recall that an EBB has the same block number as its predecessor, so this
  -- @succ@ is even correct when @hdr@ is an EBB.
  BlockContext (succ (blockNo hdr)) (headerPoint hdr)

-- | Determine the 'BlockContext' for a block about to be forged from the
-- current slot, ChainDB chain fragment, and ChainDB tip block number
--
-- The 'bcPrevPoint' will either refer to the header at the tip of the current
-- chain or, in case there is already a block in this slot (e.g. another node
-- was also elected leader and managed to produce a block before us), the tip's
-- predecessor. If the chain is empty, then it will refer to the chain's anchor
-- point, which may be genesis.
mkCurrentBlockContext ::
  forall blk.
  RunNode blk =>
  -- | the current slot, i.e. the slot of the block about to be forged
  SlotNo ->
  -- | the current chain fragment
  --
  -- Recall that the anchor point is the tip of the ImmutableDB.
  AnchoredFragment (Header blk) ->
  -- | the event records the cause of the failure
  Either (TraceForgeEvent blk) (BlockContext blk)
mkCurrentBlockContext currentSlot c = case c of
  Empty AF.AnchorGenesis ->
    -- The chain is entirely empty.
    Right $ BlockContext (expectedFirstBlockNo (Proxy @blk)) GenesisPoint
  Empty (AF.Anchor anchorSlot anchorHash anchorBlockNo) ->
    let p :: Point blk = BlockPoint anchorSlot anchorHash
     in if anchorSlot < currentSlot
          then Right $ BlockContext (succ anchorBlockNo) p
          else Left $ TraceSlotIsImmutable currentSlot p anchorBlockNo
  c' :> hdr -> case blockSlot hdr `compare` currentSlot of
    -- The block at the tip of our chain has a slot number /before/ the
    -- current slot number. This is the common case, and we just want to
    -- connect our new block to the block at the tip.
    LT -> Right $ blockContextFromPrevHeader hdr
    -- The block at the tip of our chain has a slot that lies in the
    -- future. Although the chain DB should not contain blocks from the
    -- future, if the volatile DB contained such blocks on startup
    -- (due to a node clock misconfiguration) this invariant may be
    -- violated. See: https://github.com/IntersectMBO/ouroboros-consensus/blob/main/docs/website/contents/for-developers/HandlingBlocksFromTheFuture.md#handling-blocks-from-the-future
    -- Also note that if the
    -- system is under heavy load, it is possible (though unlikely) that
    -- one or more slots have passed after @currentSlot@ that we got from
    -- @onSlotChange@ and before we queried the chain DB for the block
    -- at its tip. At the moment, we simply don't produce a block if this
    -- happens.

    -- TODO: We may wish to produce a block here anyway, treating this
    -- as similar to the @EQ@ case below, but we should be careful:
    --
    -- 1. We should think about what slot number to use.
    -- 2. We should be careful to distinguish between the case where we
    --    need to drop a block from the chain and where we don't.
    -- 3. We should be careful about slot numbers and EBBs.
    -- 4. We should probably not produce a block if the system is under
    --    very heavy load (e.g., if a lot of blocks have been produced
    --    after @currentTime@).
    --
    -- See <https://github.com/IntersectMBO/ouroboros-network/issues/1462>
    GT -> Left $ TraceBlockFromFuture currentSlot (blockSlot hdr)
    -- The block at the tip has the same slot as the block we're going to
    -- produce (@currentSlot@).
    EQ ->
      Right $
        if isJust (headerIsEBB hdr)
          -- We allow forging a block that is the successor of an EBB in the
          -- same slot.
          then blockContextFromPrevHeader hdr
          -- If @hdr@ is not an EBB, then forge an alternative to @hdr@: same
          -- block no and same predecessor.
          else BlockContext (blockNo hdr) $ castPoint $ AF.headPoint c'

-- | Transactions selected for one forging opportunity, with each part's
-- measure and the size of the mempool snapshot they came from.
data TransactionsToForge blk = TransactionsToForge
  { rankingBlockTxs :: [Validated (GenTx blk)]
  , rankingBlockMeasure :: MempoolMeasure blk
  , endorserBlockTxs :: [Validated (GenTx blk)]
  , endorserBlockMeasure :: MempoolMeasure blk
  , forgingMempoolSize :: MempoolSize
  }

-- | The selection of a block that takes no transactions from the mempool.
noTransactionsToForge :: TxLimits blk => TransactionsToForge blk
noTransactionsToForge =
  TransactionsToForge
    { rankingBlockTxs = []
    , rankingBlockMeasure = Measure.zero
    , endorserBlockTxs = []
    , endorserBlockMeasure = Measure.zero
    , forgingMempoolSize = mempty
    }
