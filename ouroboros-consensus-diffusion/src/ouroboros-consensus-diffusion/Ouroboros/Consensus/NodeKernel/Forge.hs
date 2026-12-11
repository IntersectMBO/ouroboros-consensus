{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Forging blocks: 'runForge' is the loop that each forge-credentials thread
-- of 'Ouroboros.Consensus.NodeKernel.forkBlockForging' runs. It looks ahead
-- for the next slot the node leads within the lead time, prepares the block
-- for that slot ahead of it with 'prepareBlock', and forges and adopts it with
-- 'forge'.
module Ouroboros.Consensus.NodeKernel.Forge
  ( runForge
  , PreparationLeadSlots (..)
  , forge
  , firstLeadingSlot
  , prepareBlock
  , PreparedBlock
  ) where

import Cardano.Crypto.Leios (LeiosCert)
import Control.Monad
import Control.Monad.Class.MonadTimer.SI (MonadTimer, timeout)
import Control.Monad.Except
import Control.Tracer
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Maybe.Strict (StrictMaybe, maybeToStrictMaybe, strictMaybeToMaybe)
import qualified Data.Measure as Measure
import Data.Proxy
import Data.Traversable (for)
import Data.Void (Void)
import Ouroboros.Consensus.Block hiding (blockMatchesHeader)
import qualified Ouroboros.Consensus.Block as Block
import Ouroboros.Consensus.BlockchainTime
  ( BlockchainTime (..)
  , CurrentSlot (..)
  , RelativeTime
  , SystemTime (..)
  , diffRelTime
  , waitForSlot
  )
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Forecast
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory (..))
import qualified Ouroboros.Consensus.HardFork.History as HardFork
import Ouroboros.Consensus.HeaderValidation
  ( BasicEnvelopeValidation (..)
  , HeaderState (..)
  , certRbInfo
  , headerStateChainDep
  , tickHeaderState
  , validateHeader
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

-- | How many slots ahead the node looks for a slot it leads, to prepare the
-- block. One slot suffices up to medium endorser block sizes; a longer lead can
-- come when larger ones need it.
data PreparationLeadSlots
  = -- | The node forges each block without preparing it.
    NoPreparation
  | OneSlotBefore
  deriving (Eq, Show)

-- | Forge in every slot the node leads, for as long as the thread runs.
--
-- It looks ahead, from the current slot to the lead time after it, for the
-- first slot the node leads. If that is the current slot, it forges right away
-- without preparation. Otherwise it prepares the block with 'prepareBlock',
-- waits for the slot to begin, and forges the prepared block with 'forge'. Then
-- it looks further ahead, from the slot after. Finding no slot, it waits for
-- the next slot and looks again.
--
-- When preparing runs past the slot's onset, the block is forged for its slot
-- all the same, late. Only looking ahead again tells which slot it is by then.
runForge ::
  forall m blk.
  (IOLike m, MonadTimer m, RunNode blk) =>
  Tracer m (TraceLabelCreds (TraceForgeEvent blk)) ->
  Tracer m (TraceLabelCreds (ForgeStateInfo blk)) ->
  TopLevelConfig blk ->
  BlockchainTime m ->
  SystemTime m ->
  ChainDB m blk ->
  LeiosDbHandle m ->
  Mempool m blk ->
  -- | See 'Ouroboros.Consensus.Node.rnPreparedForgingLeadSlots'.
  PreparationLeadSlots ->
  -- | The certificate that the node aggregated, as 'prepareBlock' takes it.
  (Point blk -> m (Maybe LeiosCert)) ->
  -- | What 'forge' does with each endorser block it produces, given the
  -- wall-clock onset of the slot it forged it in.
  (RelativeTime -> Header blk -> StrictMaybe LeiosLedgerView -> ForgedEndorserBlock -> m ()) ->
  BlockForging m blk ->
  m Void
runForge forgeEventTracer forgeStateInfoTracer cfg btime systemTime chainDB leiosDb mempool leadTime getLeiosCert onForgedEb blockForging = do
  current <-
    atomically $
      getCurrentSlot btime >>= \case
        CurrentSlot slot _ -> pure slot
        CurrentSlotUnknown -> retry
  lookAhead 0 current
 where
  -- Forge in the first slot from this one on that the node leads, within the
  -- lead time after the current slot.
  lookAhead from current =
    leadingSlotBetween (max from current) (current + leadSlots) >>= \case
      Nothing -> do
        next <- atomically $ waitForSlot btime (current + 1)
        lookAhead from next
      Just (slot, slotOnset, isLeader)
        | slot == current -> do
            forgeIn slot slotOnset Nothing
            lookAhead (slot + 1) current
        | otherwise -> do
            prepared <- prepareFor slot slotOnset isLeader
            now <- atomically $ waitForSlot btime slot
            forgeIn slot slotOnset prepared
            lookAhead (slot + 1) now

  leadSlots = case leadTime of
    NoPreparation -> 0
    OneSlotBefore -> 1

  leadingSlotBetween = firstLeadingSlot cfg chainDB blockForging

  prepareFor =
    prepareBlock
      forgeEventTracer
      cfg
      systemTime
      chainDB
      leiosDb
      mempool
      blockForging
      getLeiosCert

  forgeIn slot slotOnset prepared =
    withEarlyExit_ $
      forge
        forgeEventTracer
        forgeStateInfoTracer
        cfg
        chainDB
        mempool
        blockForging
        (onForgedEb slotOnset)
        slot
        prepared

-- | Forge a block in the slot, if the node leads it, and add it to the ChainDB.
--
-- The block extends the current chain, or the tip's predecessor if the tip is
-- in this slot already. It is the block that 'prepareBlock' prepared for this
-- slot on that predecessor, if any. Otherwise the node forges without
-- preparation: on the predecessor's ledger state ticked to the slot, with the
-- mempool's transactions that re-apply within 'unpreparedTimeLimit', and the
-- block certifies and announces nothing.
--
-- Before announcing the endorser block or adding the block, it validates the
-- forged header as a peer would. It exits early, tracing why, when the node
-- does not lead the slot or cannot forge in it, and when the forged block is
-- invalid or not adopted.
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

      -- The proof that the node leads the slot, if it should forge a block in
      -- it; else exit early, tracing why not.
      shouldForge = \case
        ForgeStateUpdateError err -> do
          trace $ TraceForgeStateUpdateError currentSlot err
          exitEarly
        CannotForge cannotForge -> do
          trace $ TraceNodeCannotForge currentSlot cannotForge
          exitEarly
        NotLeader -> do
          trace $ TraceNodeNotLeader currentSlot
          exitEarly
        ShouldForge isLeader -> pure isLeader

  PreparedBlock{preparedLedgerState, preparedHeaderState, preparedIsLeader, preparedCert, preparedTxs} <-
    case mPrepared of
      -- Prepared for this slot on the block's predecessor, the block is forged
      -- as it stands, with the proof of leadership that looking ahead found:
      -- nothing is re-applied, and only the forge state is checked again.
      Just prepared
        | preparedSlot prepared == currentSlot
        , preparedPrevPoint prepared == bcPrevPoint -> do
            _ <-
              shouldForge
                =<< lift
                  ( checkShouldForgeWith
                      (Just (preparedIsLeader prepared))
                      blockForging
                      stateInfoTracer
                      cfg
                      currentSlot
                      ( tickChainDepState
                          (configConsensus cfg)
                          (protocolLedgerView (configLedger cfg) (preparedLedgerState prepared))
                          currentSlot
                          (headerStateChainDep (preparedHeaderState prepared))
                      )
                  )
            trace $ TraceNodeIsLeader currentSlot
            trace $ TraceForgePrepared currentSlot
            pure prepared

      -- Unprepared, due to new blocks adopted after preparation.
      -- prepareBlock should avoid this as much as possible, but it is
      -- always possible no matter how reactive the preparation logic is. We
      -- fall back to producing a normal block that fits onto the ledger
      -- still, but forego any endorser block certification or announcement.
      --
      -- Get forker corresponding to bcPrevPoint
      --
      -- This might fail if, in between choosing 'bcPrevPoint' and this call to
      -- 'ChainDB.withReadOnlyForkerAtPoint', we switched to a fork where 'bcPrevPoint'
      -- is no longer on our chain. When that happens, we simply give up on the
      -- chance to produce a block.
      _ ->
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
            isLeader <-
              shouldForge
                =<< lift (checkShouldForge blockForging stateInfoTracer cfg currentSlot tickedChainDepState)

            -- At this point we have established that we are indeed slot leader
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
                , preparedHeaderState = headerState unticked
                , preparedIsLeader = isLeader
                , preparedCert = Nothing
                , preparedTxs
                }

  let ledgerView = protocolLedgerView (configLedger cfg) preparedLedgerState
      leiosView =
        maybeToStrictMaybe . getLeiosLedgerView (Proxy @(BlockProtocol blk)) $ ledgerView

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
          , Block.fbIsLeader = preparedIsLeader
          , Block.fbLeiosCert = preparedCert
          }
  forgeRes <- lift $ Block.forgeBlock blockForging fbArgs

  let newBlock = Block.rankingBlock forgeRes

  -- Peers disconnect from a node that sends them an invalid header, and the
  -- header goes out before the ChainDB validates the block. Only a block on
  -- the tip it was forged on is checked, as forging in the Byron era may put
  -- an EBB in between.
  --
  -- TODO: Forging Byron blocks should not be needed anymore.
  when (headerPrevHash (getHeader newBlock) == pointHash bcPrevPoint) $
    case runExcept $
      validateHeader cfg ledgerView (getHeader newBlock) $
        tickHeaderState (configConsensus cfg) ledgerView currentSlot preparedHeaderState of
      Left err -> do
        trace $ TraceForgedInvalidBlock currentSlot newBlock (ExtValidationErrorHeader err)
        exitEarly
      Right _ -> pure ()

  -- What checking the block's Leios certificate takes, if it contains one, as
  -- for a block from a peer.
  let certRb =
        certRbInfo
          (configBlock cfg)
          (getHeader newBlock)
          (pointSlot bcPrevPoint)
          leiosView
          (headerStateChainDep preparedHeaderState)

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
      (announcementEbHash . crbCertifiedAnnouncement <$> strictMaybeToMaybe certRb)

  -- Add the block to the chain DB
  let txs = fbTxs fbArgs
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
-- by the ledger view forecast from the current ledger state, with the slot's
-- wall-clock onset and the proof that the node leads it. Slots before that
-- state's tip are skipped: the forecast does not cover them, and they have
-- passed.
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
      isLeaderIn slot = case runExcept $ forecastFor forecast slot of
        Left _ -> Nothing
        Right ledgerView ->
          checkIsLeader
            (configConsensus cfg)
            (canBeLeader blockForging)
            slot
            (tickChainDepState (configConsensus cfg) ledgerView slot (headerStateChainDep (headerState st)))
      start = case getTipSlot (ledgerState st) of
        Origin -> from
        NotOrigin tipSlot -> max from tipSlot
  pure $ case [(slot, isLeader) | slot <- [start .. to], Just isLeader <- [isLeaderIn slot]] of
    [] -> Nothing
    (slot, isLeader) : _ -> (\slotOnset -> (slot, slotOnset, isLeader)) <$> onset slot

-- | A block prepared for a slot that the node leads: what forging in that slot
-- takes from preparation.
-- TODO: Model mutual exclusiveness of certs and txs
-- preparedContent :: Either LeiosCert (TransactionsToForge blk)
data PreparedBlock blk = PreparedBlock
  { preparedSlot :: !SlotNo
  , preparedIsLeader :: !(IsLeader (BlockProtocol blk))
  -- ^ The proof that the node leads the slot, from looking ahead for it.
  , preparedPrevPoint :: !(Point blk)
  -- ^ The tip that the block extends.
  , preparedLedgerState :: !(TickedLedgerState blk EmptyMK)
  -- ^ The tip ticked to the slot.
  , preparedHeaderState :: !(HeaderState blk)
  -- ^ The tip's header state, which the block's header extends. Unticked, as
  -- 'certRbInfo' needs the tip's own chain-dependent state; the forge ticks it
  -- for the rest, which is cheap.
  , preparedCert :: !(Maybe LeiosCert)
  -- ^ The certificate that the block contains, of the endorser block that the
  -- block's predecessor announced.
  , preparedTxs :: !(TransactionsToForge blk)
  -- ^ The transactions of the block and of the endorser block it announces.
  }

-- | Prepare a block for the slot on the current tip, until the slot begins.
-- See Note [Preparing until the slot begins].
--
-- 'runForge' calls it ahead of a slot that the node leads, and 'forge' takes
-- the block only if the tip is still the block's predecessor by then. It
-- returns by the slot's onset, unless ticking the tip's ledger state to the
-- slot takes longer, as it may at an epoch boundary. It gives 'Nothing' only
-- if it cannot get the tip's ledger state.
--
-- The further it gets, the more the block does:
--
-- * Without a certificate of the endorser block that the tip announced, or
--   without its closure, or if the closure does not apply, the block certifies
--   nothing. It takes the mempool's transactions that re-apply on the tip until
--   it is full, and announces the endorser block of those that re-apply after
--   them.
-- * If the slot begins while the closure applies, the block certifies, with no
--   transactions.
-- * Otherwise the block certifies, with no transactions of its own, and
--   announces the endorser block of those that re-apply after the closure.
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
  -- | The certificate that the node aggregated of the endorser block that the
  -- block at this point announced, if any.
  (Point blk -> m (Maybe LeiosCert)) ->
  -- | The slot to prepare the block for, its wall-clock onset, and the proof
  -- that the node leads it.
  SlotNo ->
  RelativeTime ->
  IsLeader (BlockProtocol blk) ->
  m (Maybe (PreparedBlock blk))
prepareBlock forgeEventTracer cfg systemTime chainDB leiosDb mempool blockForging getLeiosCert slot onset isLeader =
  withEarlyExit . ChainDB.withReadOnlyForkerAtPoint chainDB VolatileTip $ \case
    Left _ -> do
      -- TODO: add / reuse a trace for this case
      exitEarly
    Right forker -> do
      unticked <- lift $ atomically $ LedgerDB.roforkerGetLedgerState forker
      let lsBefore = ledgerState unticked
      let tip = castPoint (ledgerTipPoint lsBefore)
      lift $ trace $ TraceForgePreparing slot tip
      -- NOTE: Ticking the ledger state may take long at an epoch boundary, and
      -- may even push the whole preparation into the slot the node leads. We
      -- deliberately accept this by not timing out here, because starting early
      -- will make the forge using this prepared block less late.
      let tickedExt = applyChainTick OmitLedgerEvents (ExtLedgerCfg cfg) slot unticked
      ticked <- lift . evaluate $ tickedLedgerState tickedExt
      let tickedChainDepState = tickedHeaderStateChainDep $ tickedHeaderState tickedExt

      -- The further preparing gets, the more the block does.
      lift $ case certifiableTip tip tickedChainDepState of
        Left notCertifiable -> do
          trace $ TraceForgeNotCertifiable slot notCertifiable
          prepareTxRB forker unticked ticked
        Right (announcingPoint, announcement) ->
          getLeiosCert tip >>= \case
            Nothing -> do
              trace $ TraceForgeNoLeiosCert announcingPoint
              prepareTxRB forker unticked ticked
            Just cert -> do
              let leiosPoint =
                    MkLeiosPoint
                      (realPointSlot announcingPoint)
                      (announcementEbHash announcement)
              lookupClosure leiosPoint >>= \case
                Nothing -> do
                  trace $ TraceForgeNoEndorserBlock leiosPoint
                  prepareTxRB forker unticked ticked
                Just closure -> do
                  -- Applying the closure and ticking the result is one step,
                  -- which the slot beginning cuts short. A negative time would
                  -- not time out.
                  now <- systemTimeCurrent systemTime
                  res <- timeout (max 0 $ realToFrac (onset `diffRelTime` now)) $ do
                    applied <- applyEndorserBlock lcfg (LedgerDB.roforkerReadTables forker) closure lsBefore
                    for applied $ \st ->
                      evaluate . prependDiffs st $
                        applyChainTick OmitLedgerEvents lcfg slot (forgetLedgerTables st)
                  case res of
                    Nothing -> do
                      -- TODO: trace this case of being cut short?
                      pure $ prepareCertRBWith unticked ticked cert noTransactionsToForge
                    Just (Left err) -> do
                      trace $ TraceForgeEndorserBlockNotApplicable leiosPoint err
                      prepareTxRB forker unticked ticked
                    Just (Right st) ->
                      prepareCertRBWith unticked ticked cert <$> snapshotMempoolTxs forker st Measure.zero
 where
  lcfg = configLedger cfg

  trace = traceWith forgeEventTracer . TraceLabelCreds (forgeLabel blockForging)

  -- The announcement that the block may certify, which the tip made, with the
  -- tip's point, or why it may certify none. It is the same rule as header
  -- validation, on the same ticked state.
  certifiableTip tip tickedChainDepState = do
    announcement <- leiosAnnouncementToCertify (configConsensus cfg) slot tickedChainDepState
    case pointToWithOriginRealPoint tip of
      NotOrigin announcingPoint -> Right (announcingPoint, announcement)
      -- The chain-dependent state at genesis holds no announcement.
      Origin -> Left $ NoCertifiableAnnouncement NothingAnnounced

  -- An TxRB certifies nothing, and takes the mempool's transactions that
  -- re-apply on the tip.
  prepareTxRB forker unticked ticked = do
    preparedTxs <- snapshotMempoolTxs forker ticked (blockCapacityTxMeasure lcfg ticked)
    pure
      PreparedBlock
        { preparedSlot = slot
        , preparedPrevPoint = castPoint (getTip ticked)
        , preparedLedgerState = forgetLedgerTables ticked
        , preparedHeaderState = headerState unticked
        , preparedIsLeader = isLeader
        , preparedCert = Nothing
        , preparedTxs
        }

  prepareCertRBWith unticked ticked cert preparedTxs =
    PreparedBlock
      { preparedSlot = slot
      , preparedPrevPoint = castPoint (getTip ticked)
      , preparedLedgerState = forgetLedgerTables ticked
      , preparedHeaderState = headerState unticked
      , preparedIsLeader = isLeader
      , preparedCert = Just cert
      , preparedTxs
      }

  -- The closure of the endorser block at the point, if the node holds it.
  lookupClosure point = withReader leiosDb $ \reader ->
    liftA2 MkSerialisedEndorserBlock
      <$> lookupEbBody reader point
      <*> lookupEbClosure reader point

  -- The mempool's transactions that re-apply on the state, as much as fits the
  -- given block capacity (zero for a CertRB) and the to-be-announced endorser
  -- block, until the slot begins.
  --
  -- TODO: Taking a snapshot with appropriate capacity is a stop-gap until we
  -- switch to a ledger-guided EbBuilder (and RbBuilder).
  snapshotMempoolTxs forker st blockCapacity = do
    now <- systemTimeCurrent systemTime
    getSnapshotFor
      mempool
      slot
      st
      (LedgerDB.roforkerReadTables forker)
      (blockCapacity, ebCapacityTxMeasure lcfg st)
      (realToFrac (onset `diffRelTime` now))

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
