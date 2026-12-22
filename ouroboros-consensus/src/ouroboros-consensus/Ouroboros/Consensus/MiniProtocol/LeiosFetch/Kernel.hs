{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | The node's LeiosFetch state, which all its LeiosFetch clients share, and
-- the threads that maintain it: the decision loop, which assigns the peers'
-- offers to requests, and the worker that acts on new announcements.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel
  ( LeiosFetchKernel (..)
  , LeiosFetchPeer (..)
  , LeiosPeerLifetimeId (..)
  , newLeiosFetchKernel
  , withLeiosFetchPeer
  , recordLeiosOffer
  , recordLeiosCertOffer
  , recordLeiosJumpOffers
  , ExnLeiosTwoCertificationClaims (..)
  , enqueueLeiosAnnouncement
  , leiosFetchAnnouncementFocuser
  , onForgedLeiosEb
  , leiosFetchCertificateFocuser
  , leiosFetchDecisionLoop
  , pruneLeiosFetchToImmTip
  ) where

import Control.Monad (forM_, forever, unless, when)
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.Monad.Except (runExcept)
import qualified Data.Foldable as F
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Void (Void)
import Data.Word (Word64)
import Ouroboros.Consensus.Block
  ( BlockProtocol
  , BlockSupportsProtocol (..)
  , Header
  , Point (GenesisPoint)
  , Proxy (..)
  , SlotNo (..)
  , WithOrigin (..)
  , blockPoint
  , castPoint
  , pointSlot
  , withOrigin
  )
import Ouroboros.Consensus.BlockchainTime (BlockchainTime (..), CurrentSlot (..))
import Ouroboros.Consensus.Config (TopLevelConfig, configBlock, configLedger)
import Ouroboros.Consensus.Forecast (forecastFor)
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory (..))
import qualified Ouroboros.Consensus.HardFork.History as HardFork
import Ouroboros.Consensus.HeaderStateHistory
  ( HeaderStateHistory (..)
  , HeaderStateWithTime (..)
  )
import Ouroboros.Consensus.HeaderValidation
  ( AnnTip (..)
  , HeaderState (..)
  , HeaderWithTime (..)
  , headerStatePoint
  )
import Ouroboros.Consensus.Ledger.Abstract (getTipSlot)
import Ouroboros.Consensus.Ledger.Extended (ledgerState)
import Ouroboros.Consensus.Ledger.SupportsProtocol (LedgerSupportsProtocol (..))
import Ouroboros.Consensus.Leios.Cert (LeiosClaim (..))
import Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , LeiosLedgerView (..)
  , LeiosProtocol (..)
  , leiosEbByteSizeBounds
  )
import Ouroboros.Consensus.Leios.TxCache.API (LeiosTxCache (..))
import Ouroboros.Consensus.Leios.Types
  ( ElectionId (..)
  , EndorserBlockHash
  , ForgedEndorserBlock
  , LeiosEbByteSizes (..)
  , LeiosPoint (..)
  , minCertificationSlot
  )
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client.State (JumpInfo (..))
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies
  ( LeiosFetchClientContext (..)
  , acquireForgedEb
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
  ( LeiosOutstanding (..)
  , OfferedHalves (..)
  , PeerOffer (..)
  , PeerOffers
  , assignRequestsObserved
  , emptyPeerOffers
  , focusCertifiedEb
  , focusElectionIfUnfocused
  , initializeLeiosOutstanding
  , pruneOutstandingToImmTip
  , prunePeerOffers
  , recordOfferAt
  , recordReferencedPoint
  , removePeerFromOutstanding
  , workStillNeeded
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( AnnouncingHeader (..)
  , ValidAnnouncement (..)
  )
import Ouroboros.Consensus.Storage.ChainDB.API (ChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Storage.LeiosDB.API
  ( LeiosDbHandle
  , LeiosDbReader (..)
  , withReader
  )
import Ouroboros.Consensus.Util.IOLike
  ( DiffTime
  , Exception
  , IOLike
  , STM
  , StrictMVar
  , StrictTVar
  , TQueue
  , atomically
  , bracket
  , diffTime
  , getMonotonicTime
  , modifyMVar
  , modifyMVarMasked
  , modifyMVar_
  , modifyTVar
  , newTQueueIO
  , readTQueue
  , readTVar
  , readTVarIO
  , threadDelay
  , throwIO
  , uncheckedNewMVar
  , uncheckedNewTVarM
  , writeTQueue
  , writeTVar
  )
import qualified Ouroboros.Network.AnchoredFragment as AF
import qualified Ouroboros.Network.AnchoredSeq as AS
import Ouroboros.Network.PeerSelection.LedgerPeers.Type (IsBigLedgerPeer)
import System.Random (StdGen)

-- | The node's LeiosFetch state, which all its LeiosFetch clients share.
data LeiosFetchKernel m peer blk = MkLeiosFetchKernel
  { lfkContext :: !(LeiosFetchClientContext m (LeiosPeerLifetimeId peer))
  , lfkPeers :: !(StrictTVar m (Map.Map (LeiosPeerLifetimeId peer) (LeiosFetchPeer m blk)))
  -- ^ The upstream peers the decision loop assigns requests to, each
  -- registered at most once at a time; see 'withLeiosFetchPeer'.
  , lfkNextLifetimeId :: !(StrictTVar m Word64)
  -- ^ What tells the next registration's 'LeiosPeerLifetimeId' apart from
  -- every earlier one.
  , lfkPrunedSlot :: !(StrictTVar m SlotNo)
  -- ^ The slot 'pruneLeiosFetchToImmTip' has most recently pruned the peers'
  -- offers and claims to. Nothing older is recorded afterwards, so that an
  -- offer or claim that arrives after the pruning cannot undo it.
  , lfkAnnouncements :: !(TQueue m (ValidAnnouncement blk))
  -- ^ The announcements 'leiosFetchAnnouncementFocuser' has yet to act on; see
  -- 'enqueueLeiosAnnouncement'.
  }

-- | All the connection's upstream mini-protocols share a registration.
-- The first to leave unregisters it. A later cleanup from another protocol
-- must leave a replacement's offers and reservations alone, even when the
-- mux restarts with the same @ConnectionId@. See 'withLeiosFetchPeer'.
data LeiosPeerLifetimeId peer = MkLeiosPeerLifetimeId !peer !Word64
  deriving (Eq, Ord, Show)

-- | What the node's LeiosFetch state holds about one upstream peer.
data LeiosFetchPeer m blk = MkLeiosFetchPeer
  { lfpIsBigLedgerPeer :: !IsBigLedgerPeer
  -- ^ Selects the connection's configured TX credit.
  , lfpOfferings :: !(StrictTVar m PeerOffers)
  -- ^ Both offer halves and the first closure time share the same lifetime.
  -- The immutable-tip pruner drops them together.
  , lfpCertificationClaims :: !(StrictTVar m (Map.Map ElectionId EndorserBlockHash))
  -- ^ The endorser block the peer's ChainSync roll-forwards claim is certified,
  -- per election; see 'recordLeiosCertOffer'.
  , lfpJumpedThrough :: !(StrictTVar m (Point blk))
  -- ^ The newest header of the latest ChainSync jump the peer accepted; see
  -- 'recordLeiosJumpOffers'.
  }

-- | The node's LeiosFetch state, seeded with the complete closures its LeiosDB
-- holds whose announcements the immutable tip has not passed, so that it
-- neither fetches them nor emits their acquisitions again.
newLeiosFetchKernel ::
  (IOLike m, LedgerSupportsProtocol blk) =>
  ChainDB m blk ->
  LeiosDbHandle m ->
  -- | Seeds the decision loop's PRNG.
  StdGen ->
  -- | Everything of the clients' context but the state this creates.
  ( StrictMVar m (LeiosOutstanding (LeiosPeerLifetimeId peer)) ->
    LeiosFetchClientContext m (LeiosPeerLifetimeId peer)
  ) ->
  m (LeiosFetchKernel m peer blk)
newLeiosFetchKernel chainDB leiosDb prng mkContext = do
  immTipSlot <-
    atomically $
      withOrigin (SlotNo 0) id . getTipSlot . ledgerState <$> ChainDB.getImmutableLedger chainDB
  acquired <- withReader leiosDb $ \reader ->
    scanCompleteEbClosuresNotOlderThanSlot reader immTipSlot
  outstanding <- uncheckedNewMVar $ initializeLeiosOutstanding prng acquired immTipSlot
  lfkPeers <- uncheckedNewTVarM Map.empty
  lfkNextLifetimeId <- uncheckedNewTVarM 0
  lfkPrunedSlot <- uncheckedNewTVarM immTipSlot
  lfkAnnouncements <- newTQueueIO
  pure
    MkLeiosFetchKernel
      { lfkContext = mkContext outstanding
      , lfkPeers
      , lfkNextLifetimeId
      , lfkPrunedSlot
      , lfkAnnouncements
      }

-- | Run the action with this peer's LeiosFetch state and the
-- 'LeiosPeerLifetimeId' of its registration, registering it with the decision
-- loop if no other mini-protocol of the peer has.
--
-- The first mini-protocol to end unregisters the peer and releases its
-- reservations. The decision loop can assign the work to other peers.
-- Any remaining mini-protocols keep their state but get no new work.
--
-- A connection's mini-protocols find its registration by @peer@, so
-- connections whose mini-protocols run at the same time must have different
-- @peer@s. Their @ConnectionId@s differ, by the exclusivity of @ConnectionId@s
-- (see "Ouroboros.Network.ConnectionId#exclusivity").
withLeiosFetchPeer ::
  (IOLike m, Ord peer) =>
  LeiosFetchKernel m peer blk ->
  peer ->
  IsBigLedgerPeer ->
  (LeiosPeerLifetimeId peer -> LeiosFetchPeer m blk -> m a) ->
  m a
withLeiosFetchPeer kernel peer isBig k = bracket register unregister (uncurry k)
 where
  MkLeiosFetchKernel{lfkContext, lfkPeers, lfkNextLifetimeId} = kernel

  register = do
    fresh <-
      MkLeiosFetchPeer isBig
        <$> uncheckedNewTVarM emptyPeerOffers
        <*> uncheckedNewTVarM Map.empty
        <*> uncheckedNewTVarM GenesisPoint
    atomically $ do
      peers <- readTVar lfkPeers
      -- 'LeiosPeerLifetimeId's order by their peer first, so this finds the
      -- peer's registration if it has one.
      case Map.lookupGE (MkLeiosPeerLifetimeId peer 0) peers of
        Just (lifetimeId@(MkLeiosPeerLifetimeId peer' _), existing)
          | peer' == peer -> pure (lifetimeId, existing)
        _ -> do
          n <- readTVar lfkNextLifetimeId
          writeTVar lfkNextLifetimeId (n + 1)
          let lifetimeId = MkLeiosPeerLifetimeId peer n
          writeTVar lfkPeers (Map.insert lifetimeId fresh peers)
          pure (lifetimeId, fresh)

  -- Registration removal and assignment share the outstanding-state lock.
  -- Once we release these picks, no new work can go to this registration.
  unregister (lifetimeId, _) = do
    reports <- modifyMVarMasked (lfcOutstanding lfkContext) $ \outstanding -> do
      captured <- atomically $ do
        events <- A.registrationRemoved (lfcRuntime lfkContext) lifetimeId
        modifyTVar lfkPeers (Map.delete lifetimeId)
        R.closePeer (lfcRuntime lfkContext) lifetimeId
        pure events
      pure (removePeerFromOutstanding lifetimeId outstanding, captured)
    A.emitObservations (lfcTracer lfkContext) (lfcDetailTracer lfkContext) reports

-- | Merge an offer with the peer's previous offers for this point.
-- Wake the decision loop only on a change. Ignore offers older than the
-- pruning boundary. See 'recordOfferAt' for when the first closure time
-- is recorded.
recordLeiosOffer ::
  IOLike m =>
  LeiosFetchKernel m peer blk ->
  LeiosFetchPeer m blk ->
  LeiosPoint ->
  PeerOffer ->
  m ()
recordLeiosOffer kernel MkLeiosFetchPeer{lfpOfferings} point offer = do
  now <- getMonotonicTime
  atomically $ do
    prunedSlot <- readTVar (lfkPrunedSlot kernel)
    unless (pointSlotNo point < prunedSlot) $ do
      offers <- readTVar lfpOfferings
      case recordOfferAt now point offer offers of
        Nothing -> pure ()
        Just updated -> do
          writeTVar lfpOfferings updated
          W.notifyReadiness (R.runtimeReady (lfcRuntime (lfkContext kernel)))

-- | Record the offer a peer makes by rolling forward a header that claims its
-- block contains a Leios certificate: the endorser block the certificate
-- certifies, both its body, at the size its announcement names, and its
-- closure.
--
-- That endorser block is read from the state as of the header's predecessor,
-- which announced it, so the peer chose which header to roll forward but not
-- what its predecessor announced. The certificate has not been verified yet, so
-- this only offers: what the node fetches is still up to each election's focus.
recordLeiosCertOffer ::
  forall m peer blk.
  (IOLike m, BlockSupportsProtocol blk) =>
  TopLevelConfig blk ->
  LeiosFetchKernel m peer blk ->
  LeiosFetchPeer m blk ->
  Header blk ->
  -- | The state as of the header's predecessor
  HeaderStateWithTime blk ->
  m ()
recordLeiosCertOffer cfg kernel peerVars hdr predState =
  when (getContainsLeiosCert p (validateView (configBlock cfg) hdr)) $
    -- The predecessor of a valid header that claims its block contains a
    -- certificate announced an endorser block, in an era with Leios, so the
    -- other cases cannot arise. Ignoring the header then would be harmless.
    case ( headerStateTip predHeaderState
         , getCertifiableLeiosAnnouncement p (headerStateChainDep predHeaderState)
         , hswtLeiosLedgerView predState
         ) of
      (NotOrigin predTip, Just announcement, SJust llv) -> do
        let slot = annTipSlotNo predTip
            ebHash = announcementEbHash announcement
        noteCertificationClaim
          kernel
          peerVars
          (ElectionId slot (announcementElectee announcement))
          ebHash
        recordLeiosOffer kernel peerVars (MkLeiosPoint slot ebHash) $
          MkPeerOffer
            { poEbBounds = SJust (leiosEbByteSizeBounds llv)
            , poOffered = OfferedBodyAndClosure (announcementEbSize announcement)
            }
      _ -> pure ()
 where
  p = Proxy @(BlockProtocol blk)
  predHeaderState = hswtHeaderState predState

-- | Count the peer's claim that an endorser block is certified for an
-- election, disconnecting it if it contradicts an earlier claim of the peer's.
--
-- An honest peer rolls forward only what it selects, and one chain certifies at
-- most one endorser block per election. Two chains certifying different ones
-- take two valid certificates for one election, which only a committee that
-- equivocated can produce.
--
-- Without this, a pool could equivocate its won slots into arbitrarily many
-- announcing blocks, follow each with a header claiming a certificate --- the
-- certificate is in the block body, which the node need never fetch --- and roll
-- them all forward, growing the peer's offers without bound.
--
-- A claim for an election older than what has been pruned is not counted.
noteCertificationClaim ::
  IOLike m =>
  LeiosFetchKernel m peer blk -> LeiosFetchPeer m blk -> ElectionId -> EndorserBlockHash -> m ()
noteCertificationClaim kernel MkLeiosFetchPeer{lfpCertificationClaims} elId ebHash = do
  conflict <- atomically $ do
    prunedSlot <- readTVar (lfkPrunedSlot kernel)
    claims <- readTVar lfpCertificationClaims
    if electionSlot elId < prunedSlot
      then pure Nothing
      else case Map.lookup elId claims of
        Nothing -> Nothing <$ writeTVar lfpCertificationClaims (Map.insert elId ebHash claims)
        Just claimed -> pure $ if claimed == ebHash then Nothing else Just claimed
  forM_ conflict $ \claimed -> throwIO $ ExnLeiosTwoCertificationClaims elId claimed ebHash

-- | Thrown when a peer's ChainSync roll-forwards claim that two different
-- endorser blocks are certified for one election; see 'noteCertificationClaim'.
data ExnLeiosTwoCertificationClaims
  = ExnLeiosTwoCertificationClaims !ElectionId !EndorserBlockHash !EndorserBlockHash
  deriving Show

instance Exception ExnLeiosTwoCertificationClaims

-- | 'recordLeiosCertOffer' for each header of a ChainSync jump the peer
-- accepted that its earlier jumps did not already cover.
--
-- Successive jumps along one chain overlap in all but their newest headers. If
-- this jump's fragment holds the newest header of the previous jump, it holds
-- the same headers before that one too, so those are skipped.
recordLeiosJumpOffers ::
  (IOLike m, LedgerSupportsProtocol blk) =>
  TopLevelConfig blk ->
  LeiosFetchKernel m peer blk ->
  LeiosFetchPeer m blk ->
  JumpInfo blk ->
  m ()
recordLeiosJumpOffers cfg kernel peerVars jumpInfo = do
  jumpedThrough <- readTVarIO (lfpJumpedThrough peerVars)
  forM_ (headersWithPredecessorStates jumpedThrough jumpInfo) $
    uncurry (recordLeiosCertOffer cfg kernel peerVars)
  atomically $
    writeTVar (lfpJumpedThrough peerVars) (castPoint (AF.headPoint (jTheirFragment jumpInfo)))

-- | The headers of the jump's fragment after the given point, each with the
-- state as of its predecessor.
--
-- The history holds the state after each header of the fragment and after its
-- anchor, so splitting both after the same point leaves the history's anchor
-- holding the state before the first remaining header. If neither holds that
-- point, all of the fragment is walked.
headersWithPredecessorStates ::
  forall blk.
  LedgerSupportsProtocol blk =>
  Point blk ->
  JumpInfo blk ->
  [(Header blk, HeaderStateWithTime blk)]
headersWithPredecessorStates jumpedThrough jumpInfo =
  zip
    (hwtHeader <$> AF.toOldestFirst fragment)
    (AS.anchor history : AS.toOldestFirst history)
 where
  past ::
    AS.Anchorable (WithOrigin SlotNo) a b =>
    (Either a b -> Point blk) ->
    AS.AnchoredSeq (WithOrigin SlotNo) a b ->
    AS.AnchoredSeq (WithOrigin SlotNo) a b
  past pointOf s =
    maybe s snd $
      AS.splitAfterMeasure (pointSlot jumpedThrough) ((== jumpedThrough) . pointOf) s

  fragment =
    past (either (castPoint . AF.anchorToPoint) (castPoint . blockPoint)) $
      jTheirFragment jumpInfo
  history =
    past (headerStatePoint . hswtHeaderState . either id id) $
      unHeaderStateHistory $
        jTheirHeaderStateHistory jumpInfo

-- | Commit, within the transaction in which
-- 'Ouroboros.Consensus.Leios.AnnounceState.onValidAnnouncement' accepts this
-- announcement as new and as proving no equivocation, to
-- 'leiosFetchAnnouncementFocuser' acting on it.
enqueueLeiosAnnouncement ::
  IOLike m =>
  LeiosFetchKernel m peer blk ->
  ValidAnnouncement blk ->
  STM m ()
enqueueLeiosAnnouncement kernel = writeTQueue (lfkAnnouncements kernel)

-- | Act on each announcement 'enqueueLeiosAnnouncement' commits to, in turn.
--
-- This thread must be carefully arranged to die if and only if the node is
-- shutting down. Then the transaction that accepts an announcement need only
-- include an enqueue, which this thread will definitely eventually handle.
--
-- The queue is unbounded so ChainSync and LeiosNotify never wait for space
-- in it. We expect the focuser to keep up because it receives at most one
-- announcement per election and does no disk I/O.
--
-- Pruning leaves queued announcements in place, so the number of volatile
-- elections does not bound the backlog. As the queue drains,
-- 'onNewLeiosAnnouncement' discards announcements whose slots are strictly
-- older than 'outstandingPrunedSlot'.
leiosFetchAnnouncementFocuser ::
  IOLike m =>
  LeiosFetchKernel m peer blk ->
  m Void
leiosFetchAnnouncementFocuser kernel =
  forever $ atomically (readTQueue (lfkAnnouncements kernel)) >>= onNewLeiosAnnouncement kernel

-- | List the endorser block a new announcement names as one to fetch, if it
-- takes its election's focus.
--
-- One entry per election: the announcement that takes the election's focus. A
-- second announcement for an already-focused election is an equivocation, and
-- tracking its endorser block too would let a pool double what its won slots
-- cost us. If that one turns out to be the certified one, a verified
-- certificate gives it an entry then.
onNewLeiosAnnouncement ::
  IOLike m =>
  LeiosFetchKernel m peer blk ->
  ValidAnnouncement blk ->
  m ()
onNewLeiosAnnouncement kernel valid = do
  changed <- modifyMVar lfcOutstanding $ \outstanding ->
    let tooOld = slot < outstandingPrunedSlot outstanding
        introducesFocus = not $ Map.member elId (elFocus outstanding)
        outstanding' =
          focusElectionIfUnfocused elId ebHash $
            recordReferencedPoint point (SJust announcementOnset) outstanding
     in pure $
          if tooOld || not introducesFocus
            then (outstanding, False)
            else (outstanding', True)
  when changed $ atomically $ W.notifyReadiness (R.runtimeReady lfcRuntime)
 where
  MkLeiosFetchClientContext{lfcOutstanding, lfcRuntime} = lfkContext kernel
  MkValidAnnouncement{announcingHeader = anc, announcementOnset} = valid
  announcement = ancAnnouncement anc
  elId = ancElectionId anc
  slot = electionSlot elId
  ebHash = announcementEbHash announcement
  point = MkLeiosPoint slot ebHash

-- | The forge's counterpart to receiving an announcement and its endorser block
-- from a peer: take in the endorser block the node's own forge produced, with
-- the header announcing it, with no peer ('acquireForgedEb').
--
-- The header must announce this endorser block.
onForgedLeiosEb ::
  IOLike m =>
  LeiosFetchKernel m peer blk ->
  AnnouncingHeader blk ->
  ForgedEndorserBlock ->
  m ()
onForgedLeiosEb kernel anc = acquireForgedEb (lfkContext kernel) (ancElectionId anc)

-- | Plan on new work or credit, or when the oldest reply at any peer
-- might be late. Keep the minimum interval even under continuous arrivals.
leiosFetchDecisionLoop ::
  forall m peer blk.
  (IOLike m, SI.MonadTimer m, Ord peer, LedgerSupportsProtocol blk, HasHardForkHistory blk) =>
  TopLevelConfig blk ->
  ChainDB m blk ->
  BlockchainTime m ->
  LeiosFetchKernel m peer blk ->
  m Void
leiosFetchDecisionLoop cfg chainDB btime kernel = forever $ do
  due <- R.nextDeadline <$> readTVarIO (R.runtimeFacts lfcRuntime)
  W.waitForWakeup (R.runtimeReady lfcRuntime) due
  iterationStart <- getMonotonicTime
  -- Keep the picks in step with reservations published to the clients.
  -- The STM actions in this pass do not wait for the network or storage.
  reports <- modifyMVarMasked lfcOutstanding $ \outstanding -> do
    now <- getMonotonicTime
    (offerings, expired, currentSlot, immLedger) <- atomically $ do
      peers <- readTVar lfkPeers
      offerings <- traverse (readTVar . lfpOfferings) peers
      expired <- A.expireHeads lfcRuntime now (`workStillNeeded` outstanding)
      (,,,) offerings expired <$> getCurrentSlot btime <*> ChainDB.getImmutableLedger chainDB
    let
      -- One forecast anchor for the whole pass: the immutable tip, which is
      -- also what the announcement validation a LeiosNotify offer rides on
      -- forecast from, so it reaches every slot such an offer names.
      --
      -- 'forecastFor' requires a slot no older than its anchor. A point the
      -- pruner has yet to drop can be older, and gets the anchor's view.
      forecastLeiosView slot =
        getLeiosLedgerView (Proxy @(BlockProtocol blk))
          <$> runExcept
            ( forecastFor
                (ledgerViewForecastAt (configLedger cfg) (ledgerState immLedger))
                (max anchorSlot slot)
            )
      anchorSlot = withOrigin (SlotNo 0) id (getTipSlot (ledgerState immLedger))
      forecastEbBounds slot = maybe (MkLeiosEbByteSizes 0 0 0) leiosEbByteSizeBounds <$> forecastLeiosView slot
      -- The current slot, and how many slots before it a point is still worth
      -- voting on, by the Leios periods of the ledger there, if the ledger
      -- reaches that far.
      mbHorizon = case currentSlot of
        CurrentSlotUnknown -> Nothing
        CurrentSlot slot _onset -> do
          llv <- either (const Nothing) id (forecastLeiosView slot)
          (_onset, slotLength) <-
            either (const Nothing) Just $
              HardFork.runQuery
                (HardFork.slotToWallclock slot)
                (hardForkSummary (configLedger cfg) (ledgerState immLedger))
          let MkLeiosLedgerView{llvAnnouncementPeriod, llvVotePeriod, llvDiffusionPeriod} = llv
              SlotNo window =
                minCertificationSlot slotLength llvAnnouncementPeriod llvVotePeriod llvDiffusionPeriod 0
          pure (slot, window)
    (outstanding', admitted) <-
      assignRequestsObserved lfcRuntime now forecastEbBounds mbHorizon offerings outstanding
    pure (outstanding', expired ++ admitted)
  A.emitObservations lfcTracer lfcDetailTracer reports
  iterationEnd <- getMonotonicTime
  threadDelay $ max 0 (loopInterval - (iterationEnd `diffTime` iterationStart))
 where
  MkLeiosFetchKernel{lfkContext, lfkPeers} = kernel
  MkLeiosFetchClientContext{lfcOutstanding, lfcRuntime, lfcTracer, lfcDetailTracer} = lfkContext

  loopInterval :: DiffTime
  loopInterval = 0.02

-- | Move each election's focus onto the endorser block a verified certificate
-- certifies, as ChainSel verifies such certificates.
--
-- This is how a node that only saw some other announcement for the election,
-- or none, because the announcing block has been on its selection since before
-- it started, comes to fetch the certified one. Each iteration focuses the
-- elections certified since the one before, so a certificate verified after
-- the offer arrived still moves the focus.
leiosFetchCertificateFocuser ::
  IOLike m =>
  -- | The claims of the new Leios certifications validated since this last
  -- returned, each with the announcement it certifies, blocking until there is
  -- one
  m (NonEmpty (LeiosClaim, LeiosAnnouncement)) ->
  LeiosFetchKernel m peer blk ->
  m Void
leiosFetchCertificateFocuser consumeValidClaims kernel = forever $ do
  validClaims <- consumeValidClaims
  modifyMVar_ lfcOutstanding $ \outstanding ->
    pure $ F.foldl' focus outstanding validClaims
  atomically $ W.notifyReadiness (R.runtimeReady lfcRuntime)
 where
  MkLeiosFetchClientContext{lfcOutstanding, lfcRuntime} = lfkContext kernel

  focus outstanding (claim, ann) =
    focusCertifiedEb
      (ElectionId (leiosClaimSlot claim) (announcementElectee ann))
      (announcementEbHash ann)
      outstanding

-- | Prune the node's LeiosFetch state, the peers' offers and claims, and the
-- LeiosTxCache to the immutable tip's slot.
--
-- The ChainDB prunes the LeiosDB only to the slot of the blocks it has copied
-- to the ImmutableDB, after a delay, so pruning the LeiosTxCache as soon as the
-- immutable tip advances usually comes first; see
-- 'Ouroboros.Consensus.Leios.TxCache.API.evictOlderThan'.
pruneLeiosFetchToImmTip ::
  IOLike m =>
  LeiosFetchKernel m peer blk ->
  SlotNo ->
  m ()
pruneLeiosFetchToImmTip kernel immTipSlot = do
  _ <- evictOlderThan lfcTxCache immTipSlot
  modifyMVar_ lfcOutstanding $ pure . pruneOutstandingToImmTip immTipSlot
  -- Offers are keyed by point and claims by election, which both order by
  -- slot first.
  atomically $ do
    writeTVar lfkPrunedSlot immTipSlot
    peersVars <- readTVar lfkPeers
    forM_ peersVars $ \vars -> do
      modifyTVar (lfpOfferings vars) (prunePeerOffers immTipSlot)
      modifyTVar
        (lfpCertificationClaims vars)
        (Map.dropWhileAntitone ((< immTipSlot) . electionSlot))
 where
  MkLeiosFetchKernel{lfkContext, lfkPeers, lfkPrunedSlot} = kernel
  MkLeiosFetchClientContext{lfcOutstanding, lfcTxCache} = lfkContext
