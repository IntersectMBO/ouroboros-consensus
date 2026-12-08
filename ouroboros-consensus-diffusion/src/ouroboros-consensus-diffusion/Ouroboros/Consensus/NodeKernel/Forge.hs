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
  ( emptyLedgerTables
  , forgetLedgerTables
  , prependDiffs
  , rawPrependDiffs
  , restrictValues'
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
  (proof, PreparedBlock{preparedLedgerState, preparedCert, preparedTxs}) <-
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

        block <- case mPrepared of
          -- Prepared for this slot on the block's predecessor, the block is
          -- forged as it stands: nothing is re-applied.
          Just prepared
            | preparedSlot prepared == currentSlot
            , preparedPrevPoint prepared == bcPrevPoint -> do
                trace $ TraceForgePrepared currentSlot
                pure prepared

          -- Unprepared, due to new blocks adopted after preparation.
          -- prepareBlock should avoid this as much as possible, but it is
          -- always possible no matter how reactive the preparation logic is. We
          -- fall back to producing a normal block that fits onto the ledger
          -- still, but forego any endorser block certification or announcement.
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

            -- Get a snapshot of the mempool that is consistent with the ledger.
            -- TODO: only prepare as much as an RB fits?
            mempoolSnapshot <-
              lift $
                getSnapshotFor
                  mempool
                  currentSlot
                  tickedLedgerState
                  (roforkerReadTables forker)
            let mempoolHash = castHash $ snapshotStateHash mempoolSnapshot
            let (txs, txsMeasure, _, _) =
                  snapshotPartitionWithInitialPayload
                    mempoolSnapshot
                    Nothing -- NOTE: no Peras cert to include for now
                    (blockCapacityTxMeasure (configLedger cfg) tickedLedgerState)
                    Measure.zero
            -- force the mempool's computation before the tracer event
            _ <- evaluate (length txs)
            _ <- evaluate mempoolHash
            -- TODO: drop the slot from this trace, it's always the currentSlot now
            trace $ TraceForgingMempoolSnapshot currentSlot bcPrevPoint mempoolHash currentSlot

            pure
              PreparedBlock
                { preparedSlot = currentSlot
                , preparedPrevPoint = bcPrevPoint
                , preparedLedgerState = forgetLedgerTables tickedLedgerState
                , preparedCert = Nothing
                , preparedTxs =
                    noTransactionsToForge
                      { rankingBlockTxs = txs
                      , rankingBlockMeasure = txsMeasure
                      }
                }
        pure (proof, block)

  let leiosView =
        maybeToStrictMaybe . getLeiosLedgerView (Proxy @(BlockProtocol blk)) $
          protocolLedgerView (configLedger cfg) preparedLedgerState

  -- TODO: DRY fields PreparedBlock and TransactionsToForge
  let fbArgs =
        Block.ForgeBlockArgs
          { Block.fbConfig = cfg
          , Block.fbCurrentBlockNo = bcBlockNo
          , Block.fbCurrentSlotNo = currentSlot
          , Block.fbPerasCert = Nothing -- No PerasCert for now
          , Block.fbCurrentTickedLedgerState = preparedLedgerState
          , Block.fbTxs = rankingBlockTxs preparedTxs
          , Block.fbEbTxs = endorserBlockTxs preparedTxs
          , Block.fbIsLeader = proof
          , Block.fbLeiosCert = fst <$> preparedCert
          }
  forgeRes <- lift $ Block.forgeBlock blockForging fbArgs

  let newBlock = Block.rankingBlock forgeRes

  whenJust (Block.endorserBlock forgeRes) $ \eb -> do
    trace $
      TraceForgedEndorserBlock
        currentSlot
        (blockHash newBlock)
        (forgedEbBody eb)
        (endorserBlockMeasure preparedTxs)
    lift $ onForgedLeiosEb (getHeader newBlock) leiosView eb

  trace $
    TraceForgedBlock
      currentSlot
      bcPrevPoint
      newBlock
      (rankingBlockMeasure preparedTxs)
      (announcementEbHash . snd <$> preparedCert)

  -- Add the block to the chain DB
  let txs = fbTxs fbArgs
      -- What checking the block's Leios certificate takes, if it contains one
      certRb =
        MkCertRbInfo
          <$> maybeToStrictMaybe (withOriginToMaybe (pointSlot bcPrevPoint))
          <*> maybeToStrictMaybe (snd <$> preparedCert)
          <*> leiosView
      noPunish = InvalidBlockPunishment.noPunishment -- no way to punish yourself

  -- Make sure that if an async exception is thrown while a block is
  -- added to the chain db, we will remove txs from the mempool.
  --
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
-- TODO: Model mutual exclusiveness of certs and txs
-- preparedContent :: Either (LeiosAnnouncement, LeiosCert) (TransactionsToForge blk)
data PreparedBlock blk = PreparedBlock
  { preparedSlot :: !SlotNo
  , preparedPrevPoint :: !(Point blk)
  -- ^ The tip that the block extends.
  , preparedLedgerState :: !(TickedLedgerState blk EmptyMK)
  -- ^ The tip ticked to the slot.
  , preparedCert :: !(Maybe (LeiosCert, LeiosAnnouncement))
  -- ^ The certificate that the block contains, with the announcement of the
  -- endorser block it certifies, which the block's predecessor made.
  , preparedTxs :: !(TransactionsToForge blk)
  -- ^ The transactions of the block and of the endorser block it announces.
  }

-- | Prepare a block for the slot on the current tip, until the slot begins.
-- See Note [Preparing until the slot begins].
--
-- It decides first whether the block certifies the endorser block that the
-- tip announced. A block that does not takes the mempool's transactions,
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
  SlotNo ->
  m (Maybe (PreparedBlock blk))
prepareBlock forgeEventTracer cfg btime chainDB leiosDb mempool blockForging getLeiosCert slot =
  fmap join . withEarlyExit . ChainDB.withReadOnlyForkerAtPoint chainDB VolatileTip $ \case
    Left _ -> exitEarly
    Right forker -> lift $ prepareOn forker
 where
  -- Prepare on the tip of the forker.
  prepareOn forker = do
    unticked <- atomically $ LedgerDB.roforkerGetLedgerState forker
    let tip = castPoint (ledgerTipPoint (ledgerState unticked))
        ticked = applyChainTick OmitLedgerEvents lcfg slot (ledgerState unticked)
    trace $ TraceForgePreparing slot tip
    case runExcept $ forecastFor (ledgerViewForecastAt lcfg (ledgerState unticked)) slot of
      Left _ -> pure Nothing
      Right ledgerView -> do
        cert <-
          certificate tip $
            tickChainDepState (configConsensus cfg) ledgerView slot (headerStateChainDep (headerState unticked))
        (rbTxs, ebTxs) <- case cert of
          Nothing -> do
            (rbTxs, st, lastTicket) <- fillRankingBlock tip ticked
            ebTxs <-
              onTip tip (pure . txsAfter lastTicket) >>= \case
                Nothing -> pure []
                Just (after, values) -> buildEb values st (withinEbCapacity st [] after)
            pure (rbTxs, ebTxs)
          Just (_, RealPoint announcingSlot _, announcement) -> do
            -- Applying the closure is one step, which the slot beginning
            -- cuts short. Without the closure, the block announces no
            -- endorser block.
            closure <-
              either (const Nothing) id
                <$> race
                  (atomically $ slotBegun btime slot)
                  (withClosure forker unticked (MkLeiosPoint announcingSlot (announcementEbHash announcement)))
            ebTxs <- case closure of
              Nothing -> pure []
              Just st -> do
                (kept, values) <- keepAfterClosure tip st
                buildEb values st kept
            pure ([], ebTxs)
        pure . Just $
          PreparedBlock
            { preparedSlot = slot
            , preparedPrevPoint = tip
            , preparedLedgerState = forgetLedgerTables ticked
            , preparedCert = (\(c, _, announcement) -> (c, announcement)) <$> cert
            , preparedTxs =
                TransactionsToForge
                  { rankingBlockTxs = map (validatedTx . txTicketTx) rbTxs
                  , rankingBlockMeasure = measureOf rbTxs
                  , endorserBlockTxs = map (validatedTx . txTicketTx) ebTxs
                  , endorserBlockMeasure = measureOf ebTxs
                  }
            }

  lcfg = configLedger cfg

  trace = traceWith forgeEventTracer . TraceLabelCreds (forgeLabel blockForging)

  -- Run the transaction, unless the slot began.
  beforeSlot :: STM m a -> m (Maybe a)
  beforeSlot stm = atomically $ (Nothing <$ slotBegun btime slot) `orElse` (Just <$> stm)

  -- The certificate that the block contains, if it may contain one and the
  -- node aggregated it, with the point of the block that announced the
  -- certified endorser block and its announcement.
  certificate tip tickedChainDepState = case certifiableTip cfg slot tip tickedChainDepState of
    Left notCertifiable -> Nothing <$ trace (TraceForgeNotCertifiable slot notCertifiable)
    Right (announcingPoint, announcement) ->
      fmap (\c -> (c, announcingPoint, announcement)) <$> getLeiosCert announcingPoint announcement

  -- Re-apply the mempool's transactions on the ledger state, a chunk at a time,
  -- until the block is full or the slot begins: the transactions that apply,
  -- the ledger state after them, and the last transaction considered. Waits
  -- for transactions while the block has room.
  fillRankingBlock tip st0 = go [] Measure.zero zeroTicketNo st0
   where
    go taken used lastTicket st =
      onTip tip (nextChunk lastTicket) >>= \case
        Just (txs, values) | chunk@(_ : _) <- fitting used txs -> do
          (kept, st') <- reapply values st chunk
          go (taken ++ kept) (used `Measure.plus` measureOf kept) (txTicketNo (last chunk)) st'
        _ -> pure (taken, st, lastTicket)

    nextChunk lastTicket snapshot = case txsAfter lastTicket snapshot of
      ([], _) -> retry
      (txs, values) -> pure (take chunkSize txs, values)

    -- The longest prefix that fits the block, as if all of it applied.
    fitting used = \case
      tx : txs
        | let used' = used `Measure.plus` txTicketSize tx
        , mmTxMeasure used' Measure.<= blockCapacityTxMeasure lcfg st0 ->
            tx : fitting used' txs
      _ -> []

  -- Keep the mempool's transactions that re-apply on the ledger state after the
  -- certified closure, a chunk at a time, until they fill the endorser block or
  -- the slot begins. Those that the closure holds or conflicts with no longer
  -- apply, so they do not go to the builder.
  --
  -- TODO The ledger's builder may take in the mempool's transactions itself,
  -- leaving out those that do not apply, once it can add to its UTxO.
  keepAfterClosure tip closure = go [] emptyLedgerTables zeroTicketNo closure
   where
    go kept values lastTicket st =
      onTip tip (pure . txsAfter lastTicket) >>= \case
        Just (txs, values')
          | chunk@(_ : _) <- withinEbCapacity closure kept (take chunkSize txs) -> do
              (kept', st') <- reapply values' st chunk
              go (kept ++ kept') values' (txTicketNo (last chunk)) st'
        _ -> pure (kept, values)

  -- Run the transaction on the mempool's snapshot, unless the slot began or the
  -- mempool is on another tip: the snapshot has the values of its transactions'
  -- inputs on its own tip only.
  onTip tip f =
    fmap join . beforeSlot $
      getSnapshot mempool >>= \snapshot ->
        if snapshotPoint snapshot == tip then Just <$> f snapshot else pure Nothing

  -- The mempool's transactions after the given one, with the values of their
  -- inputs.
  txsAfter lastTicket snapshot =
    (snapshotTxsWithDiffsAfter snapshot lastTicket, snapshotTxValues snapshot)

  -- Re-apply the transactions on the ledger state with the values of their
  -- inputs, keeping those that apply, with the ledger state after them.
  reapply values st txs = do
    let inputs = [(validatedTx tx, validatedTxDiffs tx, ticket) | ticket@(TxTicket tx _ _) <- txs]
        keys = Foldable.foldMap' (\(tx, _, _) -> getTransactionKeySets (txForgetValidated tx)) inputs
    let ReapplyTxsResult _ applied st' =
          reapplyTxs @blk @Collect lcfg slot inputs (applyMempoolDiffs (restrictValues' values keys) keys st)
        diffs = Foldable.foldl' rawPrependDiffs (DiffMK mempty) [d | (_, LedgerTables d, _) <- applied]
    pure
      ( [ticket | (_, _, ticket) <- applied]
      , st' `withLedgerTables` ltliftA2 rawPrependDiffs (projectLedgerTables st) (LedgerTables diffs)
      )

  -- The longest prefix of the transactions that the endorser block on the
  -- ledger state holds, after the given ones, by the mempool's measure, so
  -- that no more inputs are read, and transactions tried, than the builder
  -- could add.
  withinEbCapacity ::
    Ticked LedgerState blk DiffMK ->
    [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)] ->
    [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)] ->
    [TxTicket (MempoolMeasure blk) (ValidatedTxWithDiffs blk)]
  withinEbCapacity st taken =
    go (Foldable.foldl' Measure.plus Measure.zero (map (mmTxEbMeasure . txTicketSize) taken))
   where
    go used = \case
      tx : txs
        | let used' = used `Measure.plus` mmTxEbMeasure (txTicketSize tx)
        , used' Measure.<= ebCapacityTxMeasure lcfg st ->
            tx : go used' txs
      _ -> []

  -- Build the endorser block from the transactions on the ledger state with the
  -- values of their inputs, a transaction at a time, until the slot begins: the
  -- transactions it added.
  --
  -- TODO The builder takes in no more inputs once started: transactions that
  -- arrive later miss the endorser block. Take them in once the ledger's
  -- builder can add to its UTxO.
  buildEb values st candidates = do
    let keys =
          Foldable.foldMap' (getTransactionKeySets . txForgetValidated . validatedTx . txTicketTx) candidates
    start <- getMonotonicTime
    MkBuildResult{buildTxs} <-
      buildEndorserBlock
        lcfg
        onEbTxTried
        (map (validatedTx . txTicketTx) candidates)
        (applyMempoolDiffs (restrictValues' values keys) keys st)
    end <- getMonotonicTime
    trace $ TraceForgeEbBuilt slot (length buildTxs) (end `diffTime` start)
    pure (inOrder buildTxs candidates)
   where
    -- The tickets of the added transactions, which are in the order of the
    -- candidates.
    inOrder (added : rest) (candidate : candidates')
      | idOf added == idOf (validatedTx (txTicketTx candidate)) = candidate : inOrder rest candidates'
      | otherwise = inOrder (added : rest) candidates'
    inOrder _ _ = []

    idOf = txId . txForgetValidated

  -- Go on building the endorser block until the slot begins.
  onEbTxTried tx = do
    trace $ TraceForgeEbTxTried slot tx
    maybe StopValidating (const ContinueValidating) <$> beforeSlot (pure ())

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
          Right st ->
            pure . Just . prependDiffs st $
              applyChainTick OmitLedgerEvents lcfg slot (forgetLedgerTables st)

  measureOf = Foldable.foldl' Measure.plus Measure.zero . map txTicketSize

  -- How many transactions preparing takes in at a time, so that it is ready
  -- in part when the slot begins.
  chunkSize = 256

-- Note [Preparing until the slot begins]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- Preparing a block works on the tip it starts on, and stops when the block's
-- slot begins. Each step that may take long goes a little at a time and checks
-- the time in between: filling the block a chunk of transactions at a time,
-- and building the endorser block a transaction at a time. The chunk or
-- transaction in hand when the slot begins is finished, which takes a small
-- fraction of a slot. Applying a certified closure is one step, which the slot
-- beginning cuts short.
--
-- It takes the mempool's transactions, with the values of their inputs that the
-- mempool holds, only while the mempool is on the same tip, and does not wait
-- for it to get there.
--
-- This is deliberately simple and works only for small lead times: a block
-- prepared on a tip that changes before its slot is not forged, and the node
-- forges without preparation instead. Following the tip, with a lead time that
-- adapts, would make preparation more reactive, at the cost of complexity.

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
-- measure.
data TransactionsToForge blk = TransactionsToForge
  { rankingBlockTxs :: [Validated (GenTx blk)]
  , rankingBlockMeasure :: MempoolMeasure blk
  , endorserBlockTxs :: [Validated (GenTx blk)]
  , endorserBlockMeasure :: MempoolMeasure blk
  }

-- | The selection of a block that takes no transactions from the mempool.
noTransactionsToForge :: TxLimits blk => TransactionsToForge blk
noTransactionsToForge =
  TransactionsToForge
    { rankingBlockTxs = []
    , rankingBlockMeasure = Measure.zero
    , endorserBlockTxs = []
    , endorserBlockMeasure = Measure.zero
    }
