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
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Maybe.Strict (StrictMaybe, maybeToStrictMaybe)
import qualified Data.Measure as Measure
import Data.Proxy
import qualified Data.Set as Set
import Data.Traversable (mapAccumL)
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
import Ouroboros.Consensus.Ledger.Tables.Diff (Delta (..), Diff (..))
import Ouroboros.Consensus.Ledger.Tables.Utils
  ( forgetLedgerTables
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
import Ouroboros.Consensus.Mempool.TxSeq (TxSeq, TxTicket (..))
import qualified Ouroboros.Consensus.Mempool.TxSeq as TxSeq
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

            -- Take the mempool's transactions that re-apply on the ledger
            -- state, as many as fit the block.
            mempoolSnapshot <- lift $ atomically $ getSnapshot mempool
            deadline <- lift $ addTime unpreparedTimeLimit <$> getMonotonicTime
            (txs, _) <-
              lift $
                takeTxs
                  (configLedger cfg)
                  currentSlot
                  (snapshotValues mempoolSnapshot bcPrevPoint (roforkerReadTables forker))
                  (fitsRankingBlock (configLedger cfg) tickedLedgerState)
                  ((< deadline) <$> getMonotonicTime)
                  mempoolSnapshot
                  zeroTicketNo
                  tickedLedgerState
            let mempoolHash = castHash $ snapshotStateHash mempoolSnapshot
            -- force the mempool's computation before the tracer event
            _ <- evaluate (TxSeq.toSize txs)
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
                      { rankingBlockTxs = txsOf txs
                      , rankingBlockMeasure = TxSeq.toSize txs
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
-- tip announced. A block that does not takes the mempool's transactions that
-- re-apply on the tip until it is full, and announces the endorser block built
-- from those that re-apply after them. A certifying block carries no
-- transactions of its own, and announces the endorser block built from those
-- that re-apply after the certified closure.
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
        snapshot <- atomically $ getSnapshot mempool
        let readValues = snapshotValues snapshot tip (LedgerDB.roforkerReadTables forker)
            takeFrom fits = takeTxs lcfg slot readValues fits slotNotBegun snapshot
        (rbTxs, ebTxs) <- case cert of
          Nothing -> do
            (rbTxs, st) <- takeFrom (fitsRankingBlock lcfg ticked) zeroTicketNo ticked
            (candidates, _) <- takeFrom (fitsEndorserBlock st) (lastTicketNo rbTxs) st
            ebTxs <- buildEb readValues st candidates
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
              Nothing -> pure TxSeq.Empty
              Just st -> do
                (candidates, _) <- takeFrom (fitsEndorserBlock st) zeroTicketNo st
                buildEb readValues st candidates
            pure (TxSeq.Empty, ebTxs)
        pure . Just $
          PreparedBlock
            { preparedSlot = slot
            , preparedPrevPoint = tip
            , preparedLedgerState = forgetLedgerTables ticked
            , preparedCert = (\(c, _, announcement) -> (c, announcement)) <$> cert
            , preparedTxs =
                TransactionsToForge
                  { rankingBlockTxs = txsOf rbTxs
                  , rankingBlockMeasure = TxSeq.toSize rbTxs
                  , endorserBlockTxs = txsOf ebTxs
                  , endorserBlockMeasure = TxSeq.toSize ebTxs
                  }
            }

  lcfg = configLedger cfg

  trace = traceWith forgeEventTracer . TraceLabelCreds (forgeLabel blockForging)

  -- Run the transaction, unless the slot began.
  beforeSlot :: STM m a -> m (Maybe a)
  beforeSlot stm = atomically $ (Nothing <$ slotBegun btime slot) `orElse` (Just <$> stm)

  slotNotBegun = isJust <$> beforeSlot (pure ())

  -- The certificate that the block contains, if it may contain one and the
  -- node aggregated it, with the point of the block that announced the
  -- certified endorser block and its announcement.
  certificate tip tickedChainDepState = case certifiableTip cfg slot tip tickedChainDepState of
    Left notCertifiable -> Nothing <$ trace (TraceForgeNotCertifiable slot notCertifiable)
    Right (announcingPoint, announcement) ->
      fmap (\c -> (c, announcingPoint, announcement)) <$> getLeiosCert announcingPoint announcement

  -- Whether transactions of this total measure fit the endorser block on the
  -- ledger state.
  fitsEndorserBlock st used = mmTxEbMeasure used Measure.<= ebCapacityTxMeasure lcfg st

  lastTicketNo = \case
    _ TxSeq.:> ticket -> txTicketNo ticket
    _ -> zeroTicketNo

  -- Build the endorser block from the transactions on the ledger state, a
  -- transaction at a time, until the slot begins: the transactions it added.
  --
  -- TODO Hand the builder the mempool's transactions to pull from, so that
  -- only the ledger knows the capacity of the endorser block and they are not
  -- re-applied before. The builder takes in no more inputs once started, so it
  -- must be able to add to its UTxO.
  buildEb readValues st candidates = do
    let txs = txsOf candidates
        keys = Foldable.foldMap' (getTransactionKeySets . txForgetValidated) txs
    values <- readValues keys
    start <- getMonotonicTime
    MkBuildResult{buildTxs} <-
      buildEndorserBlock lcfg onEbTxTried txs (applyMempoolDiffs values keys st)
    end <- getMonotonicTime
    trace $ TraceForgeEbBuilt slot (length buildTxs) (end `diffTime` start)
    pure (TxSeq.fromList (inOrder buildTxs (TxSeq.toList candidates)))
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

-- | The transactions of a mempool snapshot after the given one that re-apply on
-- the ledger state, a chunk at a time, as long as they fit and the caller goes
-- on: those that re-applied, with the ledger state after them. Those spending
-- an input that is gone are skipped without re-applying them.
takeTxs ::
  forall m blk.
  (Monad m, RunNode blk) =>
  LedgerConfig blk ->
  SlotNo ->
  -- | The values of the given inputs on the tip of the ledger state.
  ReadLedgerTables m blk ->
  -- | Whether transactions of this total measure fit.
  (MempoolMeasure blk -> Bool) ->
  -- | Whether to go on, asked before each chunk.
  m Bool ->
  MempoolSnapshot blk ->
  TicketNo ->
  TickedLedgerState blk DiffMK ->
  m (TxSeq (MempoolMeasure blk) (ValidatedTxWithDiffs blk), TickedLedgerState blk DiffMK)
takeTxs lcfg slot readValues fits goOn snapshot after st0 =
  go TxSeq.Empty st0 mempty (snapshotTxsWithDiffsAfter snapshot after)
 where
  go taken st skippedOutputs candidates = case fitting (TxSeq.toSize taken) (take chunkSize candidates) of
    [] -> pure (taken, st)
    chunk -> do
      continue <- goOn
      if not continue
        then pure (taken, st)
        else do
          (kept, skippedOutputs', st') <- reapply st skippedOutputs chunk
          go (Foldable.foldl' (TxSeq.:>) taken kept) st' skippedOutputs' (drop (length chunk) candidates)

  -- The longest prefix that fits, as if all of it applied.
  fitting used = \case
    tx : txs
      | let used' = used `Measure.plus` txTicketSize tx
      , fits used' ->
          tx : fitting used' txs
    _ -> []

  -- Re-apply the transactions on the ledger state, keeping those that apply,
  -- with the outputs of those skipped and the ledger state after them.
  reapply st skippedOutputs txs = do
    let keys = Foldable.foldMap' (\(TxTicket tx _ _) -> txKeys tx) txs
    values <- readValues keys
    let stValues = applyMempoolDiffs values keys st
        (skippedOutputs', live) = mapAccumL (skipGone (projectLedgerTables stValues)) skippedOutputs txs
        inputs = [(validatedTx tx, validatedTxDiffs tx, ticket) | Just ticket@(TxTicket tx _ _) <- live]
        ReapplyTxsResult _ applied st' = reapplyTxs @blk @Collect lcfg slot inputs stValues
        diffs = Foldable.foldl' rawPrependDiffs (DiffMK mempty) [d | (_, LedgerTables d, _) <- applied]
    pure
      ( [ticket | (_, _, ticket) <- applied]
      , skippedOutputs'
      , st' `withLedgerTables` ltliftA2 rawPrependDiffs (projectLedgerTables st) (LedgerTables diffs)
      )

  -- An input is gone if it has no value on the ledger state, but had one on
  -- the snapshot's tip or is an output of a skipped transaction, such as one
  -- the chain holds already. A transaction spending it cannot apply.
  -- TODO: Consider the mempool sync skipping these too, to have a snapshot on
  -- the new tip sooner.
  skipGone values skippedOutputs ticket@(TxTicket tx _ _)
    | gone = (skippedOutputs <> outputs (validatedTxDiffs tx), Nothing)
    | otherwise = (skippedOutputs, Just ticket)
   where
    gone =
      ltcollapse $
        ltliftA4
          ( \(KeysMK ks) (ValuesMK vs) (ValuesMK onSnapshotTip) (KeysMK skipped) ->
              K2 $ any (\k -> Map.notMember k vs && (Map.member k onSnapshotTip || Set.member k skipped)) ks
          )
          (txKeys tx)
          values
          (snapshotTxValues snapshot)
          skippedOutputs

  txKeys = getTransactionKeySets . txForgetValidated . validatedTx

  outputs = ltmap $ \(DiffMK (Diff m)) -> KeysMK $ Map.keysSet $ Map.filter (\case Insert{} -> True; Delete -> False) m

  -- How many transactions are re-applied at a time, between asking whether
  -- to go on.
  chunkSize = 256

-- | Read the values of the inputs on the tip: from the snapshot, which holds
-- those of its transactions on its own tip, if it is on the tip, else with the
-- given reader.
snapshotValues ::
  (Monad m, RunNode blk) =>
  MempoolSnapshot blk ->
  Point blk ->
  ReadLedgerTables m blk ->
  ReadLedgerTables m blk
snapshotValues snapshot tip readTables
  | snapshotPoint snapshot == tip = pure . restrictValues' (snapshotTxValues snapshot)
  | otherwise = readTables

-- | Whether transactions of this total measure fit a ranking block on the
-- ledger state.
fitsRankingBlock ::
  RunNode blk => LedgerConfig blk -> TickedLedgerState blk DiffMK -> MempoolMeasure blk -> Bool
fitsRankingBlock lcfg st used = mmTxMeasure used Measure.<= blockCapacityTxMeasure lcfg st

txsOf :: TxSeq (MempoolMeasure blk) (ValidatedTxWithDiffs blk) -> [Validated (GenTx blk)]
txsOf = map (validatedTx . txTicketTx) . TxSeq.toList

-- | How long forging without preparation re-applies the mempool's
-- transactions.
unpreparedTimeLimit :: DiffTime
unpreparedTimeLimit = 0.1

-- Note [Preparing until the slot begins]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- Preparing a block works on the tip it starts on, and stops when the block's
-- slot begins. Each step that may take long goes a little at a time and checks
-- the time in between: taking transactions a chunk at a time, and building
-- the endorser block a transaction at a time. The chunk or
-- transaction in hand when the slot begins is finished, which takes a small
-- fraction of a slot. Applying a certified closure is one step, which the slot
-- beginning cuts short.
--
-- It takes the transactions in the mempool's snapshot when it starts, and waits
-- for no more. The mempool holds the values of their inputs on its own tip; on
-- another, they are read from the LedgerDB.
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
