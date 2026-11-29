{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Prepare a block ahead of a slot the node leads, and run one leadership
-- check and, if we are leader, forge and adopt a block.
--
-- Both run in each forge-credentials thread of
-- 'Ouroboros.Consensus.NodeKernel.forkBlockForging'.
module Ouroboros.Consensus.NodeKernel.Forge
  ( forge
  , prepareForging
  , LookedAhead
  , lookedAheadSlot
  ) where

import Cardano.Crypto.Leios (LeiosCert)
import Control.Monad
import Control.Monad.Except
import Control.Tracer
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Maybe.Strict (StrictMaybe, maybeToStrictMaybe)
import qualified Data.Measure as Measure
import Data.Proxy
import Ouroboros.Consensus.Block hiding (blockMatchesHeader)
import qualified Ouroboros.Consensus.Block as Block
import Ouroboros.Consensus.BlockchainTime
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
import Ouroboros.Consensus.Ledger.Tables.Utils (forgetLedgerTables, prependDiffs)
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
import Ouroboros.Consensus.Mempool.API (MempoolMeasure (..))
import Ouroboros.Consensus.Mempool.PreparedTxs
  ( PreparedTxs
  , emptyPreparedTxs
  , extendPreparedTxs
  , preparedTxsIsFull
  , preparedTxsLastTicket
  , preparedTxsPartition
  , preparedTxsSize
  )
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
  -- | The Leios certificate that the forged block contains, if any. The
  -- arguments are the point of the forged block's predecessor and the
  -- announcement in the predecessor's header. 'forge' calls this function
  -- only when 'leiosAnnouncementToCertify' gives that announcement.
  (RealPoint blk -> LeiosAnnouncement -> m (Maybe LeiosCert)) ->
  -- | 'forge' calls this function after 'forgeBlock' and before
  -- 'addBlockToChainDB'. The arguments are the header of the forged ranking
  -- block, the Leios part of the ledger view at its slot, and the endorser
  -- block that it announces.
  (Header blk -> StrictMaybe LeiosLedgerView -> ForgedEndorserBlock -> m ()) ->
  -- | What 'prepareForging' found for this slot, if it looked.
  Maybe (LookedAhead blk) ->
  SlotNo ->
  WithEarlyExit m ()
forge forgeEventTracer forgeStateInfoTracer cfg chainDB mempool blockForging getLeiosCert onForgedLeiosEb mLookedAhead currentSlot = do
  let trace :: TraceForgeEvent blk -> WithEarlyExit m ()
      trace =
        lift
          . traceWith forgeEventTracer
          . TraceLabelCreds (forgeLabel blockForging)

  trace $ TraceStartLeadershipCheck currentSlot

  -- Not leading this slot, as found looking ahead: only the forge state is
  -- updated.
  case mLookedAhead of
    Just (NotLeading slot tickedChainDepState)
      | slot == currentSlot ->
          void $
            getIsLeaderProof
              trace
              forgeStateInfoTracer
              blockForging
              cfg
              currentSlot
              tickedChainDepState
              (Just Nothing)
    _ -> pure ()

  BlockContext{bcBlockNo, bcPrevPoint} <- getBlockContext trace chainDB currentSlot
  trace $ TraceBlockContext currentSlot bcBlockNo bcPrevPoint

  (fbArgs, selectedTxs, forgingOnTopOf, leiosView, certifiedBy) <- case mLookedAhead of
    -- The last check: prepared for this slot on the block's predecessor, the
    -- decision and the proof of leadership hold, and nothing is re-applied.
    Just (Leading prepared)
      | preparedSlot prepared == currentSlot
      , preparedPrevPoint prepared == bcPrevPoint -> do
          proof <-
            getIsLeaderProof
              trace
              forgeStateInfoTracer
              blockForging
              cfg
              currentSlot
              (preparedChainDepState prepared)
              (Just (Just (preparedIsLeader prepared)))
          selectedTxs <- case preparedTxs prepared of
            Nothing -> pure noTransactionsToForge
            Just prepTxs -> do
              pending <- lift $ atomically $ getTxsAfter mempool (preparedTxsLastTicket prepTxs)
              trace $
                ( if not (preparedTxsIsFull prepTxs) && not (null pending)
                    then TraceForgePreparedPartial
                    else TraceForgePrepared
                )
                  currentSlot
                  (preparedTxsSize prepTxs)
              pure $ preparedTransactionsToForge prepTxs
          pure
            ( forgeBlockArgs
                bcBlockNo
                (preparedLedgerState prepared)
                selectedTxs
                proof
                (fst <$> preparedCert prepared)
            , selectedTxs
            , bcPrevPoint
            , maybeToStrictMaybe $
                getLeiosLedgerView (Proxy @(BlockProtocol blk)) (preparedLedgerView prepared)
            , snd <$> preparedCert prepared
            )
    -- Get forker corresponding to bcPrevPoint
    --
    -- This might fail if, in between choosing 'bcPrevPoint' and this call to
    -- 'ChainDB.withReadOnlyForkerAtPoint', we switched to a fork where 'bcPrevPoint'
    -- is no longer on our chain. When that happens, we simply give up on the
    -- chance to produce a block.
    _ -> ChainDB.withReadOnlyForkerAtPoint chainDB (SpecificPoint bcPrevPoint) $ \case
      Left _ -> do
        trace $ TraceNoLedgerState currentSlot bcPrevPoint
        exitEarly
      Right forker -> do
        unticked <- lift $ atomically $ LedgerDB.roforkerGetLedgerState forker

        trace $ TraceLedgerState currentSlot bcPrevPoint

        ledgerView <- getLedgerView trace cfg currentSlot unticked

        let tickedChainDepState = getTickedChainDepState cfg currentSlot unticked ledgerView

        proof <-
          getIsLeaderProof
            trace
            forgeStateInfoTracer
            blockForging
            cfg
            currentSlot
            tickedChainDepState
            Nothing

        trace $ TraceForgeUnprepared currentSlot

        tickedLedgerState <- getTickedLedgerState trace cfg currentSlot bcPrevPoint unticked

        leiosCertified <-
          case certifiableTip cfg currentSlot bcPrevPoint tickedChainDepState of
            Left notCertifiable -> do
              trace $ TraceForgeNotCertifiable currentSlot notCertifiable
              pure Nothing
            Right (announcingPoint, announcement) ->
              fmap (\cert -> (cert, (announcingPoint, announcement)))
                <$> lift (getLeiosCert announcingPoint announcement)
        let leiosCert = fst <$> leiosCertified

        -- Unprepared, a block takes only the transactions it carries itself
        -- and announces no endorser block, so that forging stays time-bounded.
        -- A certifying block carries none: the mempool's transactions were
        -- validated without the certified ones.
        selectedTxs <- case leiosCert of
          Just _ -> pure noTransactionsToForge
          Nothing -> do
            traceForgingMempoolSnapshot trace mempool currentSlot bcPrevPoint
            withoutEndorserBlock
              <$> getTransactionsToForge
                cfg
                mempool
                currentSlot
                tickedLedgerState
                forker
                Nothing -- NOTE: no Peras cert to include for now
        pure
          ( forgeBlockArgs bcBlockNo tickedLedgerState selectedTxs proof leiosCert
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

  addBlockToChainDB
    trace
    chainDB
    mempool
    currentSlot
    (fbTxs fbArgs)
    ( MkCertRbInfo
        <$> maybeToStrictMaybe (withOriginToMaybe (pointSlot forgingOnTopOf))
        <*> maybeToStrictMaybe (snd <$> certifiedBy)
        <*> leiosView
    )
    (Block.rankingBlock forgeRes)
 where
  forgeBlockArgs currentBlockNo tickedLedgerState selectedTxs proof leiosCert =
    Block.ForgeBlockArgs
      { Block.fbConfig = cfg
      , Block.fbCurrentBlockNo = currentBlockNo
      , Block.fbCurrentSlotNo = currentSlot
      , Block.fbPerasCert = Nothing -- No PerasCert for now
      , Block.fbCurrentTickedLedgerState = forgetLedgerTables tickedLedgerState
      , Block.fbTxs = rankingBlockTxs selectedTxs
      , Block.fbEbTxs = endorserBlockTxs selectedTxs
      , Block.fbIsLeader = proof
      , Block.fbLeiosCert = leiosCert
      }

-- | What a block producer decided and prepared ahead of a slot it leads, for a
-- block on a tip.
data Prepared blk = Prepared
  { preparedSlot :: !SlotNo
  , preparedPrevPoint :: !(Point blk)
  -- ^ The tip that the block extends.
  , preparedLedgerView :: !(LedgerView (BlockProtocol blk))
  , preparedChainDepState :: !(Ticked (ChainDepState (BlockProtocol blk)))
  , preparedIsLeader :: !(IsLeader (BlockProtocol blk))
  , preparedLedgerState :: !(Ticked LedgerState blk DiffMK)
  -- ^ The tip ticked to the slot.
  , preparedCert :: !(Maybe (LeiosCert, (RealPoint blk, LeiosAnnouncement)))
  -- ^ The certificate that the block contains, with the point of the block
  -- that announced the certified endorser block and its announcement.
  , preparedTxs :: !(Maybe (PreparedTxs blk))
  -- ^ The transactions of the block and of the endorser block it announces,
  -- if any.
  }

-- | What the forging thread found, looking ahead to a slot.
data LookedAhead blk
  = -- | The node does not lead the slot, as this ticked state shows.
    NotLeading !SlotNo !(Ticked (ChainDepState (BlockProtocol blk)))
  | Leading !(Prepared blk)

lookedAheadSlot :: LookedAhead blk -> SlotNo
lookedAheadSlot = \case
  NotLeading slot _ -> slot
  Leading prepared -> preparedSlot prepared

-- | Check whether this node leads the slot the lead time after the current
-- one and, if it does, prepare a block for it on the tip until that slot
-- begins. Each slot is checked once, as when forging without preparation.
--
-- What the block contains is decided here: it certifies the endorser block the
-- tip announced if the node holds a certificate for it, since quorums form well
-- before a block may certify. Its transactions keep coming in, best effort,
-- until the slot begins. When the tip changes, the preparation starts over on
-- the new tip.
prepareForging ::
  forall m blk.
  (IOLike m, RunNode blk) =>
  Tracer m (TraceLabelCreds (TraceForgeEvent blk)) ->
  TopLevelConfig blk ->
  BlockchainTime m ->
  ChainDB m blk ->
  LeiosDbHandle m ->
  Mempool m blk ->
  BlockForging m blk ->
  -- | The Leios certificate to include, as for 'forge'.
  (RealPoint blk -> LeiosAnnouncement -> m (Maybe LeiosCert)) ->
  -- | How many slots ahead to look; none if zero.
  Word ->
  -- | The share of the protocol's endorser-block capacity to forge with.
  STM m Rational ->
  SlotNo ->
  m (Maybe (LookedAhead blk))
prepareForging forgeEventTracer cfg btime chainDB leiosDb mempool blockForging getLeiosCert leadSlots readEbCapacityScale currentSlot
  | leadSlots == 0 = pure Nothing
  | otherwise = do
      st <- atomically $ ChainDB.getCurrentLedger chainDB
      case tickedAt s st of
        Nothing -> pure Nothing
        Just (_, tickedChainDepState) ->
          case checkIsLeader (configConsensus cfg) (canBeLeader blockForging) s tickedChainDepState of
            Nothing -> pure $ Just $ NotLeading s tickedChainDepState
            Just isLeader -> fmap Leading <$> prepare isLeader
 where
  s = currentSlot + fromIntegral leadSlots

  lcfg = configLedger cfg

  trace = traceWith forgeEventTracer . TraceLabelCreds (forgeLabel blockForging)

  -- The ledger view and the ticked chain-dependent state at the slot, on this
  -- ledger state, if it can forecast that far.
  tickedAt slot st = either (const Nothing) Just $ runExcept $ do
    ledgerView <- forecastFor (ledgerViewForecastAt lcfg (ledgerState st)) slot
    pure (ledgerView, getTickedChainDepState cfg slot st ledgerView)

  -- Prepare on the tip until the slot begins, starting over whenever the tip
  -- changes. The proof of leadership holds on any tip, as it depends only on
  -- the epoch's nonce and stake distribution.
  prepare :: IsLeader (BlockProtocol blk) -> m (Maybe (Prepared blk))
  prepare isLeader = do
    result <- withEarlyExit $
      ChainDB.withReadOnlyForkerAtPoint chainDB VolatileTip $ \case
        Left _ -> pure Nothing
        Right forker -> lift $ prepareOn isLeader forker
    maybe (prepare isLeader) pure (join result)

  -- What was prepared at the slot, or 'Nothing' if the tip changed.
  prepareOn isLeader forker = do
    unticked <- atomically $ LedgerDB.roforkerGetLedgerState forker
    let tip = castPoint (ledgerTipPoint (ledgerState unticked))
    case tickedAt s unticked of
      Nothing -> pure (Just Nothing)
      Just (ledgerView, tickedChainDepState) -> do
        let ticked = applyChainTick OmitLedgerEvents lcfg s (ledgerState unticked)
        ebCapacityScale <- atomically readEbCapacityScale
        cert <- case certifiableTip cfg s tip tickedChainDepState of
          Left notCertifiable -> do
            trace $ TraceForgeNotCertifiable s notCertifiable
            pure Nothing
          Right (announcingPoint, announcement) ->
            fmap (\c -> (c, (announcingPoint, announcement)))
              <$> getLeiosCert announcingPoint announcement
        mPrepTxs <- case cert of
          Nothing ->
            pure $ Just $ emptyPreparedTxs lcfg s (blockCapacityTxMeasure lcfg ticked) ebCapacityScale ticked
          -- Applying the closure takes no longer than until the slot; a block
          -- certifying without it announces no endorser block.
          Just (_, (RealPoint announcingSlot _, announcement)) ->
            either (const Nothing) id
              <$> race
                (atomically $ untilSlotOrTipChange tip retry)
                ( certifying
                    forker
                    unticked
                    ebCapacityScale
                    (MkLeiosPoint announcingSlot (announcementEbHash announcement))
                )
        let prepared prepTxs =
              Prepared
                { preparedSlot = s
                , preparedPrevPoint = tip
                , preparedLedgerView = ledgerView
                , preparedChainDepState = tickedChainDepState
                , preparedIsLeader = isLeader
                , preparedLedgerState = ticked
                , preparedCert = cert
                , preparedTxs = prepTxs
                }
        fmap (Just . prepared) <$> case mPrepTxs of
          Nothing -> fmap (const Nothing) <$> atomically (untilSlotOrTipChange tip retry)
          Just prepTxs -> fmap Just <$> fill tip forker prepTxs

  -- Take in the mempool's transactions until the slot begins: the prepared
  -- transactions at the slot, or 'Nothing' if the tip changed. The chunk in
  -- hand when the slot begins is finished.
  fill tip forker = go
   where
    go pt =
      atomically (untilSlotOrTipChange tip (txsFor pt)) >>= \case
        Just (Just txs) -> extendPreparedTxs (ledgerStateReadOnlyForker forker) pt txs >>= go
        Just Nothing -> pure (Just pt)
        Nothing -> pure Nothing

    txsFor pt
      | preparedTxsIsFull pt = retry
      | otherwise = do
          txs <- getTxsAfter mempool (preparedTxsLastTicket pt)
          if null txs then retry else pure (take chunkSize txs)

  -- Run the transaction, but stop waiting when the slot begins ('Just
  -- Nothing') or the tip changes ('Nothing').
  untilSlotOrTipChange tip continue = do
    slotNow <- getCurrentSlot btime
    tip' <- ChainDB.getTipPoint chainDB
    case slotNow of
      CurrentSlot now _ | now >= s -> pure (Just Nothing)
      _
        | tip' /= tip -> pure Nothing
        | otherwise -> Just . Just <$> continue

  -- Prepared transactions on the tip with the closure of the endorser block it
  -- announced applied, ticked to the slot, if the node holds that closure.
  certifying forker unticked ebCapacityScale point = do
    mClosure <- withReader leiosDb $ \reader ->
      liftA2 MkSerialisedEndorserBlock
        <$> lookupEbBody reader point
        <*> lookupEbClosure reader point
    case mClosure of
      Nothing -> pure Nothing
      Just closure ->
        applyEndorserBlock lcfg (LedgerDB.roforkerReadTables forker) closure (ledgerState unticked) >>= \case
          Left _ -> pure Nothing
          Right withClosure ->
            let ticked = applyChainTick OmitLedgerEvents lcfg s (forgetLedgerTables withClosure)
             in -- A certifying block carries no transactions of its own.
                pure $ Just $ emptyPreparedTxs lcfg s Measure.zero ebCapacityScale (prependDiffs withClosure ticked)

  -- How many transactions preparing takes in at a time, so that it is ready
  -- in part when the slot begins.
  chunkSize = 256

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

-- | Figure out which block to connect to
--
-- Normally this will be the current block at the tip, but it may be the
-- /previous/ block, if there were multiple slot leaders
getBlockContext ::
  (IOLike m, RunNode blk) =>
  (TraceForgeEvent blk -> WithEarlyExit m ()) ->
  ChainDB m blk ->
  SlotNo ->
  WithEarlyExit m (BlockContext blk)
getBlockContext trace chainDB currentSlot = do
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

-- | Add a forged block to the ChainDB, tracing whether it was adopted, and
-- removing its transactions from the mempool if it turned out to be invalid.
addBlockToChainDB ::
  (IOLike m, RunNode blk) =>
  (TraceForgeEvent blk -> WithEarlyExit m ()) ->
  ChainDB m blk ->
  Mempool m blk ->
  SlotNo ->
  [Validated (GenTx blk)] ->
  -- | What checking the block's Leios certificate takes, if it contains one
  StrictMaybe CertRbInfo ->
  blk ->
  WithEarlyExit m ()
addBlockToChainDB trace chainDB mempool currentSlot txs certRb newBlock = do
  let noPunish = InvalidBlockPunishment.noPunishment -- no way to punish yourself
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

-- | Obtain the ticked ledger view for 'currentSlot', required in order to
-- construct the ticked 'ChainDepState'.
getLedgerView ::
  (IOLike m, RunNode blk) =>
  (TraceForgeEvent blk -> WithEarlyExit m ()) ->
  TopLevelConfig blk ->
  SlotNo ->
  ExtLedgerState blk EmptyMK ->
  WithEarlyExit m (LedgerView (BlockProtocol blk))
getLedgerView trace cfg currentSlot unticked = do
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
  pure ledgerView

-- | Tick the 'ChainDepState' for the 'SlotNo' we're producing a block for. We
-- only need the ticked 'ChainDepState' to check whether we're a leader.
-- This is much cheaper than ticking the entire 'ExtLedgerState'.
getTickedChainDepState ::
  RunNode blk =>
  TopLevelConfig blk ->
  SlotNo ->
  ExtLedgerState blk EmptyMK ->
  LedgerView (BlockProtocol blk) ->
  Ticked (ChainDepState (BlockProtocol blk))
getTickedChainDepState cfg currentSlot unticked ledgerView =
  tickChainDepState
    (configConsensus cfg)
    ledgerView
    currentSlot
    (headerStateChainDep (headerState unticked))

-- | Check whether we are leader for 'currentSlot', given the ticked
-- 'ChainDepState', and obtain the leadership proof if so. What 'checkIsLeader'
-- gave when looking ahead to the slot is not computed again.
getIsLeaderProof ::
  (IOLike m, RunNode blk) =>
  (TraceForgeEvent blk -> WithEarlyExit m ()) ->
  Tracer m (TraceLabelCreds (ForgeStateInfo blk)) ->
  BlockForging m blk ->
  TopLevelConfig blk ->
  SlotNo ->
  Ticked (ChainDepState (BlockProtocol blk)) ->
  -- | What 'checkIsLeader' gave looking ahead, if it ran.
  Maybe (Maybe (IsLeader (BlockProtocol blk))) ->
  WithEarlyExit m (IsLeader (BlockProtocol blk))
getIsLeaderProof trace forgeStateInfoTracer blockForging cfg currentSlot tickedChainDepState mLookedAhead = do
  proof <- do
    shouldForge <-
      lift $ case mLookedAhead of
        Nothing ->
          checkShouldForge blockForging labelledTracer cfg currentSlot tickedChainDepState
        Just mIsLeader ->
          checkShouldForgeWith blockForging labelledTracer cfg currentSlot tickedChainDepState mIsLeader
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
  pure proof
 where
  labelledTracer = contramap (TraceLabelCreds (forgeLabel blockForging)) forgeStateInfoTracer

-- | Tick the ledger state for the 'SlotNo' we're producing a block for
getTickedLedgerState ::
  (IOLike m, RunNode blk) =>
  (TraceForgeEvent blk -> WithEarlyExit m ()) ->
  TopLevelConfig blk ->
  SlotNo ->
  Point blk ->
  ExtLedgerState blk EmptyMK ->
  WithEarlyExit m (Ticked LedgerState blk DiffMK)
getTickedLedgerState trace cfg currentSlot bcPrevPoint unticked = do
  let tickedLedgerState =
        applyChainTick
          OmitLedgerEvents
          (configLedger cfg)
          currentSlot
          (ledgerState unticked)

  _ <- evaluate tickedLedgerState
  trace $ TraceForgeTickedLedgerState currentSlot bcPrevPoint
  pure tickedLedgerState

-- | Get a snapshot of the mempool that is consistent with the ledger, and
-- trace it.
--
-- NOTE: It is possible that due to adoption of new blocks the /current/
-- ledger will have changed. This doesn't matter: we will produce a block
-- that fits onto the ledger we got above; if the ledger in the meantime
-- changes, the block we produce here may or may not be adopted, but it
-- won't be invalid.
traceForgingMempoolSnapshot ::
  IOLike m =>
  (TraceForgeEvent blk -> WithEarlyExit m ()) ->
  Mempool m blk ->
  SlotNo ->
  Point blk ->
  WithEarlyExit m ()
traceForgingMempoolSnapshot trace mempool currentSlot bcPrevPoint = do
  (mempoolHash, mempoolSlotNo) <- lift $ atomically $ do
    snap <- getSnapshot mempool -- only used for its tip-like information
    pure (castHash $ snapshotStateHash snap, snapshotSlotNo snap)

  _ <- evaluate mempoolHash

  trace $ TraceForgingMempoolSnapshot currentSlot bcPrevPoint mempoolHash mempoolSlotNo

-- | Transactions selected for one forging opportunity, with each part's
-- measure and the size of the mempool snapshot they came from.
data TransactionsToForge blk = TransactionsToForge
  { rankingBlockTxs :: [Validated (GenTx blk)]
  , rankingBlockMeasure :: MempoolMeasure blk
  , endorserBlockTxs :: [Validated (GenTx blk)]
  , endorserBlockMeasure :: MempoolMeasure blk
  , forgingMempoolSize :: MempoolSize
  }

-- | The selection of a block that takes no transactions from the mempool. Its
-- 'forgingMempoolSize' is zero, because 'forge' reads no mempool snapshot.
noTransactionsToForge :: TxLimits blk => TransactionsToForge blk
noTransactionsToForge =
  TransactionsToForge
    { rankingBlockTxs = []
    , rankingBlockMeasure = Measure.zero
    , endorserBlockTxs = []
    , endorserBlockMeasure = Measure.zero
    , forgingMempoolSize = mempty
    }

-- | The selection without the transactions for an endorser block, so that the
-- block announces none.
withoutEndorserBlock :: TxLimits blk => TransactionsToForge blk -> TransactionsToForge blk
withoutEndorserBlock selected =
  selected{endorserBlockTxs = [], endorserBlockMeasure = Measure.zero}

-- | Get a snapshot of the mempool that is consistent with the given ticked
-- ledger state. Select the transactions for the ranking block and for the
-- endorser block from this snapshot.
getTransactionsToForge ::
  (IOLike m, RunNode blk) =>
  TopLevelConfig blk ->
  Mempool m blk ->
  SlotNo ->
  Ticked LedgerState blk DiffMK ->
  ReadOnlyForker m l blk ->
  Maybe (PerasCert blk) ->
  WithEarlyExit m (TransactionsToForge blk)
getTransactionsToForge cfg mempool currentSlot tickedLedgerState forker mbPerasCert = lift $ do
  mempoolSnapshot <-
    getSnapshotFor
      mempool
      currentSlot
      tickedLedgerState
      (roforkerReadTables forker)

  let
    certSize = toMempoolMeasure <$> mbPerasCert
    (rankingBlockTxs, rankingBlockMeasure, endorserBlockTxs, endorserBlockMeasure) =
      snapshotPartitionWithInitialPayload
        mempoolSnapshot
        certSize
        (blockCapacityTxMeasure (configLedger cfg) tickedLedgerState)
        (ebCapacityTxMeasure (configLedger cfg) tickedLedgerState)

    toMempoolMeasure ::
      ( TxLimits blk
      , HasSizeForBlockBodyInclusion (TxMeasurePhase1 blk) (PerasCert blk)
      ) =>
      PerasCert blk ->
      MempoolMeasure blk
    toMempoolMeasure cert =
      MempoolMeasure
        { mmTxMeasure =
            TxMeasure
              { tmPhase1 = getSizeForBlockBodyInclusion cert
              , tmPhase2 = Measure.zero
              }
        , mmTxEbMeasure = Measure.zero
        , mmDiffTime = Measure.zero
        }

  -- NB respect the capacity of the ledger state we're extending,
  -- which is /not/ 'snapshotLedgerState'

  _ <- evaluate (length rankingBlockTxs)

  pure
    TransactionsToForge
      { rankingBlockTxs
      , rankingBlockMeasure
      , endorserBlockTxs
      , endorserBlockMeasure
      , forgingMempoolSize = snapshotMempoolSize mempoolSnapshot
      }

-- | Select the transactions for the ranking block and for the endorser block
-- from the prepared transactions. NOTE: no Peras cert to include for now.
preparedTransactionsToForge ::
  RunNode blk =>
  PreparedTxs blk ->
  TransactionsToForge blk
preparedTransactionsToForge prepTxs =
  TransactionsToForge
    { rankingBlockTxs
    , rankingBlockMeasure
    , endorserBlockTxs
    , endorserBlockMeasure
    , forgingMempoolSize = preparedTxsSize prepTxs
    }
 where
  (rankingBlockTxs, rankingBlockMeasure, endorserBlockTxs, endorserBlockMeasure) =
    preparedTxsPartition prepTxs
