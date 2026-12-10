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
import Control.Monad.Class.MonadTimer.SI (MonadTimer, timeout)
import Control.Monad.Except
import Control.Tracer
import Data.Functor ((<&>))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Maybe.Strict (StrictMaybe, maybeToStrictMaybe)
import qualified Data.Measure as Measure
import Data.Proxy
import Ouroboros.Consensus.Block hiding (blockMatchesHeader)
import qualified Ouroboros.Consensus.Block as Block
import Ouroboros.Consensus.BlockchainTime
  ( RelativeTime
  , SystemTime (..)
  , diffRelTime
  )
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Forecast
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory (..))
import qualified Ouroboros.Consensus.HardFork.History as HardFork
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

  let stateInfoTracer =
        contramap (TraceLabelCreds (forgeLabel blockForging)) forgeStateInfoTracer

      -- Interpret a 'ShouldForge' verdict: trace and exit early unless we
      -- should indeed forge, in which case return the leadership proof.
      handleShouldForge :: ShouldForge blk -> WithEarlyExit m (IsLeader (BlockProtocol blk))
      handleShouldForge = \case
        ForgeStateUpdateError err -> do
          trace $ TraceForgeStateUpdateError currentSlot err
          exitEarly
        CannotForge cannotForge -> do
          trace $ TraceNodeCannotForge currentSlot cannotForge
          exitEarly
        NotLeader -> do
          trace $ TraceNodeNotLeader currentSlot
          exitEarly
        ShouldForge p -> pure p

  PreparedBlock{preparedProof, preparedLedgerState, preparedCert, preparedTxs} <-
    case mPrepared of
      -- Prepared for this slot on the block's predecessor: the ledger state
      -- and the election proof it was checked against haven't changed, so
      -- the block is forged as it stands, nothing is re-applied, and
      -- neither the ledger view nor the leader check need redoing, only the
      -- forge state's.
      Just prepared
        | preparedSlot prepared == currentSlot
        , preparedPrevPoint prepared == bcPrevPoint -> do
            void $
              handleShouldForge
                =<< lift (checkShouldForgePrepared blockForging stateInfoTracer cfg prepared)
            trace $ TraceNodeIsLeader currentSlot
            trace $ TraceForgePrepared currentSlot
            pure prepared

      -- Unprepared, due to new blocks adopted after preparation.
      -- prepareBlock should avoid this as much as possible, but it is
      -- always possible no matter how reactive the preparation logic is. We
      -- fall back to producing a normal block that fits onto the ledger
      -- still, but forego any endorser block certification or announcement.
      _ ->
        -- Get forker corresponding to bcPrevPoint
        --
        -- This might fail if, in between choosing 'bcPrevPoint' and this call to
        -- 'ChainDB.withReadOnlyForkerAtPoint', we switched to a fork where 'bcPrevPoint'
        -- is no longer on our chain. When that happens, we simply give up on the
        -- chance to produce a block.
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

            preparedProof <-
              handleShouldForge
                =<< lift (checkShouldForge blockForging stateInfoTracer cfg currentSlot tickedChainDepState)

            trace $ TraceNodeIsLeader currentSlot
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
            -- state, as much as fits the block.
            (mempoolHashBefore, mempoolSlotNoBefore) <- lift $ atomically $ do
              snap <- getSnapshot mempool -- only used for its tip-like information
              pure (castHash $ snapshotStateHash snap, snapshotSlotNo snap)
            _ <- evaluate mempoolHashBefore
            let blockCapacity = blockCapacityTxMeasure (configLedger cfg) tickedLedgerState
            preparedTxs <-
              lift $
                getSnapshotFor
                  mempool
                  currentSlot
                  tickedLedgerState
                  (roforkerReadTables forker)
                  (blockCapacity, Measure.zero)
                  unpreparedTimeLimit
            _ <- evaluate (length (rankingBlockTxs preparedTxs))
            trace $ TraceForgingMempoolSnapshot currentSlot bcPrevPoint mempoolHashBefore mempoolSlotNoBefore

            pure
              PreparedBlock
                { preparedSlot = currentSlot
                , preparedPrevPoint = bcPrevPoint
                , preparedLedgerState = forgetLedgerTables tickedLedgerState
                , preparedProof
                , preparedTickedChainDepState = tickedChainDepState
                , preparedCert = Nothing
                , preparedTxs
                }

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
          , Block.fbIsLeader = preparedProof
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

-- | Like 'checkShouldForge', but for a slot already prepared for, so the
-- leader check needs no redoing: it reuses 'preparedProof' instead of
-- rechecking 'checkIsLeader'. 'updateForgeState' and 'checkCanForge' still
-- run as normal, against 'preparedTickedChainDepState'.
checkShouldForgePrepared ::
  Monad m =>
  BlockForging m blk ->
  Tracer m (ForgeStateInfo blk) ->
  TopLevelConfig blk ->
  PreparedBlock blk ->
  m (ShouldForge blk)
checkShouldForgePrepared
  BlockForging{updateForgeState, checkCanForge}
  forgeStateInfoTracer
  cfg
  PreparedBlock{preparedSlot, preparedTickedChainDepState, preparedProof} =
    updateForgeState cfg preparedSlot preparedTickedChainDepState >>= \case
      ForgeStateUpdateFailed err -> pure $ ForgeStateUpdateError err
      ForgeStateUpdateSuppressed -> pure NotLeader
      ForgeStateUpdated info -> do
        traceWith forgeStateInfoTracer info
        pure $ case checkCanForge cfg preparedSlot preparedTickedChainDepState preparedProof info of
          Left cannotForge -> CannotForge cannotForge
          Right () -> ShouldForge preparedProof

-- | The first slot from the first to the last given one that the node leads,
-- by the ledger view forecast from the current ledger state, with the slot's
-- wall-clock onset and the proof that the node leads it.
firstLeadingSlot ::
  (IOLike m, RunNode blk) =>
  TopLevelConfig blk ->
  ChainDB m blk ->
  BlockForging m blk ->
  SlotNo ->
  SlotNo ->
  m (Maybe (SlotNo, RelativeTime, IsLeader (BlockProtocol blk)))
firstLeadingSlot cfg chainDB blockForging from to = do
  st <- atomically $ ChainDB.getCurrentLedger chainDB
  let forecast = ledgerViewForecastAt (configLedger cfg) (ledgerState st)
      onset slot =
        either (const Nothing) (Just . fst) $
          HardFork.runQuery
            (HardFork.slotToWallclock slot)
            (hardForkSummary (configLedger cfg) (ledgerState st))
      leads slot = case runExcept $ forecastFor forecast slot of
        Left _ -> Nothing
        Right ledgerView ->
          checkIsLeader
            (configConsensus cfg)
            (canBeLeader blockForging)
            slot
            (tickChainDepState (configConsensus cfg) ledgerView slot (headerStateChainDep (headerState st)))
  pure $ do
    (slot, proof) <-
      listToMaybe $
        mapMaybe (\slot -> (,) slot <$> leads slot) [from .. to]
    slotOnset <- onset slot
    pure (slot, slotOnset, proof)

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
  , preparedProof :: !(IsLeader (BlockProtocol blk))
  -- ^ The proof that the node leads 'preparedSlot', from 'firstLeadingSlot'.
  , preparedTickedChainDepState :: !(Ticked (ChainDepState (BlockProtocol blk)))
  -- ^ The tip's 'ChainDepState' ticked to the slot, as checked against for
  -- 'preparedProof' and 'preparedCert'.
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
-- re-apply on the tip until it is full, and announces the endorser block of
-- those that re-apply after them. A certifying block carries no transactions
-- of its own, and announces the endorser block of those that re-apply after
-- the certified closure.
prepareBlock ::
  forall m blk.
  (IOLike m, MonadTimer m, RunNode blk) =>
  Tracer m (TraceLabelCreds (TraceForgeEvent blk)) ->
  TopLevelConfig blk ->
  SystemTime m ->
  ChainDB m blk ->
  LeiosDbHandle m ->
  Mempool m blk ->
  BlockForging m blk ->
  -- | The Leios certificate that the block contains, if any. The arguments are
  -- the point of the tip and the announcement in its header.
  (RealPoint blk -> LeiosAnnouncement -> m (Maybe LeiosCert)) ->
  -- | The slot to prepare the block for, and its wall-clock onset.
  SlotNo ->
  RelativeTime ->
  -- | The proof that the node leads the slot, from 'firstLeadingSlot'.
  IsLeader (BlockProtocol blk) ->
  m (Maybe (PreparedBlock blk))
prepareBlock forgeEventTracer cfg systemTime chainDB leiosDb mempool blockForging getLeiosCert slot onset proof =
  withEarlyExit . ChainDB.withReadOnlyForkerAtPoint chainDB VolatileTip $ \case
    Left _ -> exitEarly
    Right forker -> do
      unticked <- lift $ atomically $ LedgerDB.roforkerGetLedgerState forker
      let tip = castPoint (ledgerTipPoint (ledgerState unticked))
          ticked = applyChainTick OmitLedgerEvents lcfg slot (ledgerState unticked)
      lift $ trace $ TraceForgePreparing slot tip
      _ <- lift $ evaluate ticked
      ledgerView <- case runExcept $ forecastFor (ledgerViewForecastAt lcfg (ledgerState unticked)) slot of
        Left _ -> exitEarly
        Right ledgerView -> pure ledgerView
      let tickedChainDepState =
            tickChainDepState (configConsensus cfg) ledgerView slot (headerStateChainDep (headerState unticked))
      cert <- lift $ certificate tip tickedChainDepState
      -- The ledger state that the block's transactions re-apply on, with the
      -- capacity of the block for them.
      start <- lift $ case cert of
        Nothing -> pure $ Just (ticked, blockCapacityTxMeasure lcfg ticked)
        Just (_, RealPoint announcingSlot _, announcement) -> do
          -- Applying the closure is one step, which the slot beginning cuts
          -- short. Without the closure, the block announces no endorser
          -- block. A negative time would not time out.
          now <- systemTimeCurrent systemTime
          timeout
            (max 0 $ realToFrac (onset `diffRelTime` now))
            (withClosure forker unticked (MkLeiosPoint announcingSlot (announcementEbHash announcement)))
            <&> \case
              Just (Just st) -> Just (st, Measure.zero)
              _ -> Nothing
      preparedTxs <- lift $ case start of
        Nothing -> pure noTransactionsToForge
        Just (st, blockCapacity) -> do
          -- TODO: Taking a snapshot with appropriate capacity is a stop-gap
          -- until we switch to a ledger-guided EbBuilder (and RbBuilder).
          let ebCapacity = ebCapacityTxMeasure lcfg st
          now <- systemTimeCurrent systemTime
          let timeLimit = realToFrac (onset `diffRelTime` now)
          getSnapshotFor
            mempool
            slot
            st
            (LedgerDB.roforkerReadTables forker)
            (blockCapacity, ebCapacity)
            timeLimit
      pure
        PreparedBlock
          { preparedSlot = slot
          , preparedPrevPoint = tip
          , preparedLedgerState = forgetLedgerTables ticked
          , preparedProof = proof
          , preparedTickedChainDepState = tickedChainDepState
          , preparedCert = (\(c, _, announcement) -> (c, announcement)) <$> cert
          , preparedTxs
          }
 where
  lcfg = configLedger cfg

  trace = traceWith forgeEventTracer . TraceLabelCreds (forgeLabel blockForging)

  -- The certificate that the block contains, if it may contain one and the
  -- node aggregated it, with the point of the block that announced the
  -- certified endorser block and its announcement.
  certificate tip tickedChainDepState = case certifiableTip cfg slot tip tickedChainDepState of
    Left notCertifiable -> Nothing <$ trace (TraceForgeNotCertifiable slot notCertifiable)
    Right (announcingPoint, announcement) ->
      fmap (\c -> (c, announcingPoint, announcement)) <$> getLeiosCert announcingPoint announcement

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
          -- Applying the closure is lazy, so force it here for the slot
          -- beginning to cut it short.
          Right st ->
            fmap Just . evaluate . prependDiffs st $
              applyChainTick OmitLedgerEvents lcfg slot (forgetLedgerTables st)

-- | How long forging without preparation re-applies the mempool's
-- transactions.
unpreparedTimeLimit :: DiffTime
unpreparedTimeLimit = 0.1

-- Note [Preparing until the slot begins]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- Preparing a block works on the tip it starts on, and stops when the block's
-- slot begins. It gets the mempool's snapshot for the slot with the time until
-- then, and the mempool re-applies its transactions a step at a time, checking
-- the time in between. The step in hand when the slot begins is finished,
-- which takes a small fraction of a slot. Applying a certified closure is one
-- step, which the slot beginning cuts short.
--
-- It takes the transactions in the mempool when it gets the snapshot, and
-- waits for no more. The mempool holds the values of their inputs on its own
-- tip; on another, they are read from the LedgerDB.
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
