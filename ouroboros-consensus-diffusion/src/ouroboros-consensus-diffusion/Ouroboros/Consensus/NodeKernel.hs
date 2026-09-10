{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Ouroboros.Consensus.NodeKernel
  ( -- * Node kernel
    MempoolCapacityBytesOverride (..)
  , NodeKernel (..)
  , NodeKernelArgs (..)
  , PreparationLeadSlots (..)
  , TraceForgeEvent (..)
  , getImmTipSlot
  , getMempoolReader
  , getMempoolWriter
  , getPeersFromCurrentLedger
  , getPeersFromCurrentLedgerAfterSlot
  , initNodeKernel
  , leiosDeadlinePruner
  , leiosDeadlinePrunerInterval
  , toConsensusMode
  ) where

import Cardano.Base.Bytes (byteArrayToByteString)
import Cardano.Base.FeatureFlags (CardanoFeatureFlag (..))
import Cardano.Crypto.Leios (LeiosCert, LeiosSigningKey)
import Cardano.Network.ConsensusMode (ConsensusMode (..))
import Cardano.Network.LedgerStateJudgement (LedgerStateJudgement (..))
import Cardano.Network.NodeToNode
  ( ConnectionId (..)
  , MiniProtocolParameters (..)
  , NodeToNodeVersion
  , mkNodeTxDecisionPolicy
  , txSubmissionConfigForVersion
  )
import Cardano.Network.PeerSelection.Bootstrap (UseBootstrapPeers)
import Cardano.Network.PeerSelection.LocalRootPeers
  ( OutboundConnectionsState (..)
  )
import Cardano.Slotting.Slot (WithOrigin (..))
import qualified Control.Concurrent.Class.MonadSTM as LazySTM
import qualified Control.Concurrent.Class.MonadSTM.Strict as StrictSTM
import Control.DeepSeq (force)
import Control.Monad
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.ResourceRegistry
import Control.Tracer
import Data.Bifunctor (second)
import Data.Bits (finiteBitSize)
import Data.ByteString (ByteString)
import Data.Data (Typeable)
import Data.Either (partitionEithers)
import Data.Foldable (for_, traverse_)
import Data.Function (on)
import Data.Functor ((<&>))
import Data.Hashable (Hashable)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Time.Clock (NominalDiffTime)
import Data.Void (Void)
import Data.Word (Word64)
import Ouroboros.Consensus.Block hiding (blockMatchesHeader)
import Ouroboros.Consensus.BlockchainTime
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Genesis.Governor (gddWatcher)
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory)
import qualified Ouroboros.Consensus.HardFork.History.EraParams as HF
import Ouroboros.Consensus.HardFork.History.Qry (slotToPerasRoundNo')
import Ouroboros.Consensus.HeaderValidation
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Ledger.SupportsPeerSelection
import Ouroboros.Consensus.Leios.Acquisitions
  ( LeiosAcquisition (..)
  , LeiosAcquisitions (..)
  )
import Ouroboros.Consensus.Leios.AnnounceState
  ( AnnounceState
  , newAnnounceState
  , onValidAnnouncement
  )
import Ouroboros.Consensus.Leios.Cert (LeiosClaim)
import Ouroboros.Consensus.Leios.NotifyLog
  ( NotifyLog
  , leiosOfferRelay
  , newNotifyLog
  , pruneNotifyLog
  )
import Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , LeiosLedgerView
  , LeiosProtocol (..)
  )
import Ouroboros.Consensus.Leios.TxCache
  ( defaultLeiosTxCacheShift
  , newHashTableLeiosTxCache
  , worstCaseCacheTxCount
  )
import Ouroboros.Consensus.Leios.TxCache.Optimized (ExnLeiosTxCacheConfig (..))
import Ouroboros.Consensus.Leios.Types
  ( ForgedEndorserBlock
  , LeiosMempoolTxs (..)
  , LeiosPoint
  , TxHash
  , toRankingBlockHash
  )
import Ouroboros.Consensus.Leios.VoteState (VoteState, getCertificate, newVoteState, pruneVotes)
import Ouroboros.Consensus.Leios.Voting
  ( VotingEnv (..)
  , runLeiosVoting
  )
import Ouroboros.Consensus.Mempool
import qualified Ouroboros.Consensus.MiniProtocol.BlockFetch.ClientInterface as BlockFetchClientInterface
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client
  ( ChainSyncClientHandle (..)
  , ChainSyncClientHandleCollection (..)
  , ChainSyncState (..)
  , newChainSyncClientHandleCollection
  )
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client.HistoricityCheck
  ( HistoricityCheck
  )
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client.InFutureCheck
  ( ClockSkew
  , SomeHeaderInFutureCheck
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies (LeiosFetchClientContext (..))
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision (defaultLeiosFetchStaticEnv)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel
  ( LeiosFetchKernel
  , LeiosPeerLifetimeId (..)
  , leiosFetchAnnouncementFocuser
  , leiosFetchCertificateFocuser
  , leiosFetchDecisionLoop
  , newLeiosFetchKernel
  , onForgedLeiosEb
  , pruneLeiosFetchToImmTip
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( LeiosAnnouncementAgeLimits
  , ValidAnnouncement (..)
  , validHeaderAnnouncement
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.State
  ( LeiosNotifyPeerState
  , pruneLeiosNotifyPeerVotes
  )
import Ouroboros.Consensus.Network.LeiosFetch (maxLeiosFetchIngressBytes)
import Ouroboros.Consensus.Network.NodeToNode.LeiosNotify (pruneLeiosNotifyToImmTip)
import Ouroboros.Consensus.Node.GSM (GsmNodeKernelArgs (..))
import qualified Ouroboros.Consensus.Node.GSM as GSM
import Ouroboros.Consensus.Node.Genesis
  ( GenesisNodeKernelArgs (..)
  , LoEAndGDDConfig (..)
  , LoEAndGDDNodeKernelArgs (..)
  , setGetLoEFragment
  )
import Ouroboros.Consensus.Node.Run
import Ouroboros.Consensus.Node.Tracers
import Ouroboros.Consensus.NodeKernel.Forge (PreparationLeadSlots (..), runForge)
import Ouroboros.Consensus.Peras.Cert.Inclusion (PerasCertInclusionRulesDecision (..))
import Ouroboros.Consensus.Peras.Context (runQueryWithContextHandle)
import Ouroboros.Consensus.Peras.Vote.Forging (PerasVoteForging (..))
import Ouroboros.Consensus.Peras.Voting.Rules (PerasVotingRulesDecision (..))
import Ouroboros.Consensus.Peras.Weight (weightBoostOfFragment)
import Ouroboros.Consensus.Protocol.Abstract
import Ouroboros.Consensus.Storage.ChainDB.API (ChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Storage.ChainDB.Init (InitChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.Init as InitChainDB
import Ouroboros.Consensus.Storage.LeiosDB.API
  ( LeiosDbHandle
  , allocateWriter
  )
import Ouroboros.Consensus.Util.AnchoredFragment
  ( preferAnchoredCandidate
  )
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.LeakyBucket
  ( atomicallyWithMonotonicTime
  )
import Ouroboros.Consensus.Util.Orphans ()
import Ouroboros.Consensus.Util.STM
import Ouroboros.Consensus.Util.Time (nominalDelay)
import qualified Ouroboros.Network.AnchoredFragment as AF
import Ouroboros.Network.Block (castTip, tipFromHeader)
import Ouroboros.Network.BlockFetch
import Ouroboros.Network.BlockFetch.ClientState
  ( mapTraceFetchClientState
  )
import Ouroboros.Network.BlockFetch.Decision.Trace
  ( TraceDecisionEvent (..)
  )
import Ouroboros.Network.PeerSelection.Governor.Types
  ( PublicPeerSelectionState (..)
  )
import Ouroboros.Network.PeerSharing
  ( PeerSharingAPI
  , PeerSharingRegistry
  , newPeerSharingAPI
  , newPeerSharingRegistry
  , ps_POLICY_PEER_SHARE_MAX_PEERS
  , ps_POLICY_PEER_SHARE_STICKY_TIME
  )
import Ouroboros.Network.TxSubmission.Inbound.V1
  ( TxSubmissionInitDelay
  , TxSubmissionMempoolWriter
  )
import qualified Ouroboros.Network.TxSubmission.Inbound.V1 as Inbound
import Ouroboros.Network.TxSubmission.Inbound.V2 (TxDecisionPolicy, TxSubmissionConfig)
import Ouroboros.Network.TxSubmission.Inbound.V2.Registry
  ( PeerTxRegistry
  , SharedTxStateVar
  , TxSubmissionCountersVar
  , newPeerTxRegistry
  , newSharedTxStateVar
  , newTxSubmissionCountersVar
  , txCountersThreadV2
  )
import Ouroboros.Network.TxSubmission.Inbound.V2.Types
  ( emptySharedTxState
  )
import Ouroboros.Network.TxSubmission.Mempool.Reader
  ( TxSubmissionMempoolReader
  )
import qualified Ouroboros.Network.TxSubmission.Mempool.Reader as MempoolReader
import System.Random (StdGen, splitGen)

{-------------------------------------------------------------------------------
  Relay node
-------------------------------------------------------------------------------}

-- | Interface against running relay node
data NodeKernel m addrNTN addrNTC blk = NodeKernel
  { getChainDB :: ChainDB m blk
  -- ^ The 'ChainDB' of the node
  , getLeiosDB :: LeiosDbHandle m
  -- ^ The node's LeiosDB
  , getMempool :: Mempool m blk
  -- ^ The node's mempool
  , getTopLevelConfig :: TopLevelConfig blk
  -- ^ The node's top-level static configuration
  , getFetchClientRegistry ::
      FetchClientRegistry
        (ConnectionId addrNTN)
        (HeaderWithTime blk)
        blk
        (BlockFetchClientInterface.MatchedBlock blk)
        m
  -- ^ The fetch client registry, used for the block fetch clients.
  , getKeepAliveRegistry :: KeepAliveRegistry (ConnectionId addrNTN) m
  -- ^ The keep alive registry, used for the block fetch clients.
  , getFetchMode :: STM m FetchMode
  -- ^ The fetch mode, used by diffusion.
  , getGsmState :: STM m GSM.GsmState
  -- ^ The GSM state, used by diffusion. A ledger judgement can be derived
  -- from it with 'GSM.gsmStateToLedgerJudgement'.
  , getChainSyncHandles :: ChainSyncClientHandleCollection (ConnectionId addrNTN) m blk
  -- ^ The kill handle and exposed state for each ChainSync client.
  , getPeerSharingRegistry :: PeerSharingRegistry addrNTN m
  -- ^ Read the current peer sharing registry, used for interacting with
  -- the PeerSharing protocol
  , getTracers :: Tracers m (ConnectionId addrNTN) addrNTC blk
  -- ^ The node's tracers
  , setBlockForging :: [MkBlockForging m blk] -> m ()
  -- ^ Set block forging
  --
  -- When set with the empty list '[]' block forging will be disabled.
  , setPerasVoteForging :: Maybe (PerasVoteForging m blk) -> m ()
  -- ^ Set Peras vote forging.
  --
  -- When set with 'Nothing', Peras vote forging will be disabled.
  , getPeerSharingAPI :: PeerSharingAPI addrNTN StdGen m
  , getOutboundConnectionsState ::
      StrictTVar m OutboundConnectionsState
  , getDiffusionPipeliningSupport ::
      DiffusionPipeliningSupport
  , getBlockchainTime :: BlockchainTime m
  , getPeerTxRegistry :: PeerTxRegistry m (ConnectionId addrNTN)
  -- ^ Per-peer tx-submission state: in-flight tracking and counters.
  , getSharedTxStateVar :: SharedTxStateVar m (ConnectionId addrNTN) (GenTxId blk)
  -- ^ Shared state of all `TxSubmission` clients.
  , getTxCountersVar :: TxSubmissionCountersVar m
  -- ^ Accumulator for tx-submission counters of disconnected peers.
  , getTxDecisionPolicy :: TxDecisionPolicy
  -- ^ Tx-submission decision policy.
  , getLeiosNotifyClientStates ::
      StrictTVar m (Map (ConnectionId addrNTN) (StrictTVar m (LeiosNotifyPeerState blk)))
  -- ^ The state of each LeiosNotify client, by upstream peer, which
  -- 'leiosImmutableTipPruner' prunes.
  , getLeiosAnnounceState :: AnnounceState m blk
  -- ^ The announcements the node has accepted, from whichever peer.
  , getLeiosVoteState :: VoteState m blk
  -- ^ The votes the node has accepted from any peer, which decides which of
  -- them it relays.
  , getLeiosNotifyLog :: NotifyLog m blk
  -- ^ What the node relays to its downstream peers over LeiosNotify.
  , getLeiosFetchKernel :: LeiosFetchKernel m (ConnectionId addrNTN) blk
  -- ^ What the node's LeiosFetch clients share.
  , getTxSubmissionConfig :: NodeToNodeVersion -> TxSubmissionConfig
  -- ^ The tx-submission configuration of a connection, by its negotiated
  -- version.
  }

-- | Arguments required when initializing a node
data NodeKernelArgs m addrNTN addrNTC blk = NodeKernelArgs
  { tracers :: Tracers m (ConnectionId addrNTN) addrNTC blk
  , registry :: ResourceRegistry m
  , cfg :: TopLevelConfig blk
  , featureFlags :: Set CardanoFeatureFlag
  , btime :: BlockchainTime m
  , systemTime :: SystemTime m
  , chainDB :: ChainDB m blk
  , leiosDB :: LeiosDbHandle m
  -- ^ Whoever opened it closes it, once the node kernel's threads have stopped.
  , leiosAcquisitions :: LeiosAcquisitions m
  -- ^ Where the node's LeiosFetch emits what it acquires.
  , nextNewLeiosValidClaims :: STM m (NonEmpty (LeiosClaim, LeiosAnnouncement))
  -- ^ The claims of the new Leios certifications validated since this last
  -- returned, each with the announcement it certifies, blocking until there is
  -- one; see 'Ouroboros.Consensus.Leios.NewValidClaims.NewLeiosValidClaims'.
  -- The node kernel is its only consumer.
  , leiosFetchRng :: StdGen
  -- ^ Seeds the LeiosFetch decision loop's PRNG.
  , leiosTxCacheSalt :: (Word64, Word64)
  -- ^ Secret salt for the cache's SipHash, independent of the decision-loop
  -- PRNG. The standard IO node arguments obtain it from OS entropy; tests
  -- supply it explicitly so simulations remain deterministic.
  , leiosAnnouncementAgeLimits :: LeiosAnnouncementAgeLimits
  -- ^ How old an announcement the node relays or accepts.
  , initChainDB :: StorageConfig blk -> InitChainDB m blk -> m ()
  , chainSyncFutureCheck :: SomeHeaderInFutureCheck m blk
  , maxClockSkew :: ClockSkew
  -- ^ The most that an honest peer's clock may differ from ours.
  , chainSyncHistoricityCheck ::
      m GSM.GsmState ->
      HistoricityCheck m blk
  -- ^ See 'HistoricityCheck' for details.
  , blockFetchSize :: Header blk -> SizeInBytes
  , mempoolCapacityOverride :: MempoolCapacityBytesOverride
  , mempoolTimeoutConfig :: Maybe MempoolTimeoutConfig
  , preparedForgingLeadSlots :: PreparationLeadSlots
  -- ^ See 'Ouroboros.Consensus.Node.rnPreparedForgingLeadSlots'.
  , miniProtocolParameters :: MiniProtocolParameters
  , blockFetchConfiguration :: BlockFetchConfiguration
  , keepAliveRng :: StdGen
  , gsmArgs :: GsmNodeKernelArgs m blk
  , getUseBootstrapPeers :: STM m UseBootstrapPeers
  , peerSharingRng :: StdGen
  , txTierRng :: StdGen
  -- ^ Seeds the inbound tx-submission registry: the coin that draws which
  -- inbound peers are polled for txids at full speed, and the peers' jitter.
  , txSubmissionInitDelay :: TxSubmissionInitDelay
  , publicPeerSelectionStateVar ::
      StrictSTM.StrictTVar m (PublicPeerSelectionState addrNTN)
  , genesisArgs :: GenesisNodeKernelArgs m blk
  , getDiffusionPipeliningSupport :: DiffusionPipeliningSupport
  }

debugLog :: IOLike m => Tracer m TestnetTrace -> String -> m ()
debugLog tracer logMsg = do
  traceWith tracer $ DebugLog $ Text.pack logMsg

advertController ::
  (IOLike m, StandardHash blk, HasHeader (Header blk)) =>
  Tracer m TestnetTrace -> ChainDB m blk -> m b
advertController tracer chainDB = forever $ do
  certs <- atomically $ ChainDB.getPerasCertIds chainDB
  votes <- atomically $ ChainDB.getPerasVoteIds chainDB
  currChain <- atomically $ ChainDB.getCurrentChain chainDB
  perasWeights0 <- atomically $ ChainDB.getPerasWeightSnapshot chainDB
  point <- atomically $ ChainDB.getTipPoint chainDB
  blockNum0 <- atomically $ ChainDB.getTipBlockNo chainDB
  let chainLen = AF.length $ currChain
      perasWeights = forgetFingerprint perasWeights0
      boost = unPerasWeight (weightBoostOfFragment perasWeights currChain)
      (slotNo, blockHashStr) =
        case point of
          GenesisPoint -> (0, "")
          BlockPoint s h -> (unSlotNo s, show h)
      blockNum =
        case blockNum0 of
          Origin -> 0
          At bn -> unBlockNo bn
  traceWith tracer $
    AdvertLog
      (Set.size certs)
      (Set.size votes)
      chainLen
      boost
      slotNo
      blockHashStr
      blockNum
  SI.threadDelay 3

initNodeKernel ::
  forall m addrNTN addrNTC blk.
  ( IOLike m
  , SI.MonadTimer m
  , RunNode blk
  , Ord addrNTN
  , Hashable addrNTN
  , Typeable addrNTN
  ) =>
  NodeKernelArgs m addrNTN addrNTC blk ->
  m (NodeKernel m addrNTN addrNTC blk)
initNodeKernel
  args@NodeKernelArgs
    { registry
    , cfg
    , featureFlags
    , tracers
    , chainDB
    , leiosDB
    , leiosAcquisitions
    , nextNewLeiosValidClaims
    , leiosFetchRng
    , leiosTxCacheSalt
    , leiosAnnouncementAgeLimits
    , initChainDB
    , blockFetchConfiguration
    , btime
    , gsmArgs
    , peerSharingRng
    , txTierRng
    , publicPeerSelectionStateVar
    , genesisArgs
    , getDiffusionPipeliningSupport
    , miniProtocolParameters
    , systemTime
    , preparedForgingLeadSlots
    } = do
    debugLog (testnetTracer tracers) "Initialized the Node Kernel"

    -- These 'TVar's are lazy because both forging wrappers contain closures
    -- that prevent them from implementing the required 'NoThunks' instances.
    blockForgingVar :: LazySTM.TMVar m [MkBlockForging m blk] <-
      LazySTM.newTMVarIO []
    perasVoteForgingVar :: LazySTM.TVar m (Maybe (PerasVoteForging m blk)) <-
      LazySTM.newTVarIO Nothing

    initChainDB (configStorage cfg) (InitChainDB.fromFull chainDB)

    st <- initInternalState args
    let IS
          { blockFetchInterface
          , fetchClientRegistry
          , keepAliveRegistry
          , mempool
          , peerSharingRegistry
          , varChainSyncHandles
          , varGsmState
          } = st

    -- Back the ChainDB's slot clock with the wall-clock slot, to allow ticking
    -- the PerasEpochContextResolver to the current wall-clock slot.
    ChainDB.setChainClock chainDB $
      -- Supposedly the ChainClock is no longer gonna be needed after we
      -- implement forecasting for the PerasEpochContextResolver, and anchor it
      -- to the immutable tip instead of the volatile tip.
      --
      -- However, in the event that we still need to back the ChainDB's slot
      -- clock to tick the resolver on mainnet Peras, we should make sure that
      -- we don't tick when a node is still syncing.
      --
      -- So we could replace the line below by:
      --
      -- readTVar varGsmState >>= \case
      --   GSM.CaughtUp -> getCurrentSlot btime
      --     _ -> pure CurrentSlotUnknown
      getCurrentSlot btime

    varOutboundConnectionsState <- newTVarIO UntrustedState

    do
      let GsmNodeKernelArgs{..} = gsmArgs
          gsmTracerArgs =
            ( castTip . either AF.anchorToTip tipFromHeader . AF.head . fst
            , gsmTracer tracers
            )

      let gsm =
            GSM.realGsmEntryPoints
              gsmTracerArgs
              GSM.GsmView
                { GSM.antiThunderingHerd = Just gsmAntiThunderingHerd
                , GSM.getCandidateOverSelection = do
                    weights <- ChainDB.getPerasWeightSnapshot chainDB
                    pure $ \(headers, _lst) state ->
                      case AF.intersectionPoint headers (csCandidate state) of
                        Nothing -> GSM.CandidateDoesNotIntersect
                        Just{} ->
                          GSM.WhetherCandidateIsBetter $ -- precondition requires intersection
                            shouldSwitch
                              ( preferAnchoredCandidate
                                  (configBlock cfg)
                                  (forgetFingerprint weights)
                                  headers
                                  (csCandidate state)
                              )
                , GSM.peerIsIdle = csIdling
                , GSM.durationUntilTooOld =
                    gsmDurationUntilTooOld
                      <&> \wd (_headers, lst) ->
                        GSM.getDurationUntilTooOld wd (getTipSlot lst)
                , GSM.equivalent = (==) `on` (AF.headPoint . fst)
                , GSM.getChainSyncStates = fmap cschState <$> cschcMap varChainSyncHandles
                , GSM.getCurrentSelection = do
                    headers <- ChainDB.getCurrentChainWithTime chainDB
                    extLedgerState <- ChainDB.getCurrentLedger chainDB
                    return (headers, ledgerState extLedgerState)
                , GSM.minCaughtUpDuration = gsmMinCaughtUpDuration
                , GSM.setCaughtUpPersistentMark = \upd ->
                    (if upd then GSM.touchMarkerFile else GSM.removeMarkerFile)
                      gsmMarkerFileView
                , GSM.writeGsmState = \gsmState ->
                    atomicallyWithMonotonicTime $ \time -> do
                      writeTVar varGsmState gsmState
                      GSM.recordGsmState gsmHasBeenCaughtUp gsmState
                      handles <- cschcMap varChainSyncHandles
                      traverse_ (($ time) . ($ gsmState) . cschOnGsmStateChanged) handles
                , GSM.isHaaSatisfied = do
                    readTVar varOutboundConnectionsState <&> \case
                      -- See the upstream Haddocks for the exact conditions under
                      -- which the diffusion layer is in this state.
                      TrustedStateWithExternalPeers -> True
                      UntrustedState -> False
                }
      judgment <- GSM.gsmStateToLedgerJudgement <$> readTVarIO varGsmState
      void $ forkLinkedThread registry "NodeKernel.GSM" $ case judgment of
        TooOld -> GSM.enterPreSyncing gsm
        YoungEnough -> GSM.enterCaughtUp gsm

    peerSharingAPI <-
      newPeerSharingAPI
        publicPeerSelectionStateVar
        peerSharingRng
        ps_POLICY_PEER_SHARE_STICKY_TIME
        ps_POLICY_PEER_SHARE_MAX_PEERS

    sharedTxStateVar <- newSharedTxStateVar emptySharedTxState
    txDecisionPolicy <- either throwIO pure (mkNodeTxDecisionPolicy miniProtocolParameters)
    -- A local root, as the governor's public state says, is polled at full speed.
    peerTxRegistry <-
      newPeerTxRegistry
        txTierRng
        ( (\pss -> (`Set.member` localRootAddrs pss) . remoteAddress)
            <$> StrictSTM.readTVar publicPeerSelectionStateVar
        )
    txCountersVar <- newTxSubmissionCountersVar mempty

    case gnkaLoEAndGDDArgs genesisArgs of
      LoEAndGDDDisabled -> pure ()
      LoEAndGDDEnabled lgArgs -> do
        varLoEFragment <- newTVarIO $ AF.Empty AF.AnchorGenesis
        setGetLoEFragment
          (readTVar varGsmState)
          (readTVar varLoEFragment)
          (lgnkaLoEFragmentTVar lgArgs)

        void $
          forkLinkedWatcher registry "NodeKernel.GDD" $
            gddWatcher
              cfg
              (gddTracer tracers)
              chainDB
              (lgnkaGDDRateLimit lgArgs)
              (readTVar varGsmState)
              (cschcMap varChainSyncHandles)
              varLoEFragment

    -- Before anything that acquires runs, so that the offer relay misses no
    -- acquisition.
    nextLeiosAcquisition <- subscribeLeiosAcquisitions leiosAcquisitions

    void $
      forkLinkedThread registry "NodeKernel.objDiffusionAdvert" $
        advertController (testnetTracer tracers) chainDB

    -- Run the block fetch logic in the background. This will call
    -- 'addFetchedBlock' whenever a new block is downloaded.
    void $
      forkLinkedThread registry "NodeKernel.blockFetchLogic" $
        blockFetchLogic
          (contramap castTraceFetchDecision $ blockFetchDecisionTracer tracers)
          (contramap (fmap castTraceFetchClientState) $ blockFetchClientTracer tracers)
          blockFetchInterface
          fetchClientRegistry
          keepAliveRegistry
          blockFetchConfiguration

    leiosNotifyLog <- newNotifyLog
    leiosAnnounceState <- newAnnounceState leiosAnnouncementAgeLimits leiosNotifyLog
    leiosVoteState <- newVoteState (leiosVoteStateTracer tracers) leiosAnnounceState leiosNotifyLog
    leiosNotifyClientStates <- newTVarIO Map.empty
    void $
      forkLinkedThread registry "NodeKernel.leiosDeadlinePruner" $
        leiosDeadlinePruner systemTime leiosNotifyLog leiosVoteState leiosNotifyClientStates

    -- Keep the decision-loop generator separate from the independently
    -- supplied secret salt: peers choose the cache's keys and can observe
    -- outputs of other protocol PRNGs.
    let (leiosFetchPrng, _) = splitGen leiosFetchRng
        (salt0, salt1) = leiosTxCacheSalt
    -- Preallocate the cache's backing arrays here: at the default shift of 22,
    -- entries take 160 MiB and the occupancy bitset another 0.5 MiB.
    -- Keep at least one bucket free for backward-shift deletion. Check the
    -- production configuration here; tests deliberately use smaller tables.
    when
      ( defaultLeiosTxCacheShift < 6
          || defaultLeiosTxCacheShift > finiteBitSize (0 :: Int) - 7
          || toInteger worstCaseCacheTxCount >= 2 ^ defaultLeiosTxCacheShift
      )
      $ throwIO (InvalidLeiosCacheCapacity defaultLeiosTxCacheShift worstCaseCacheTxCount)
    leiosTxCache <- newHashTableLeiosTxCache defaultLeiosTxCacheShift salt0 salt1
    let votingEnv =
          MkVotingEnv
            { votingConfig = cfg
            , votingChainDB = chainDB
            , votingLeiosDb = leiosDB
            , votingTxCache = leiosTxCache
            , votingAnnounceState = leiosAnnounceState
            , votingVoteState = leiosVoteState
            , votingSystemTime = systemTime
            , votingTracer = leiosVotingTracer tracers
            , votingSubscribeAcquiredEbTxs = subscribeAcquiredEbTxs leiosAcquisitions
            }
    leiosWriter <- allocateWriter registry leiosDB
    leiosFetchKernel <-
      newLeiosFetchKernel chainDB leiosDB leiosFetchPrng $ \outstanding ready ->
        MkLeiosFetchClientContext
          { lfcStaticEnv = defaultLeiosFetchStaticEnv (fromIntegral maxLeiosFetchIngressBytes)
          , lfcOutstanding = outstanding
          , lfcReady = ready
          , lfcTxCache = leiosTxCache
          , lfcWriter = leiosWriter
          , lfcNotify = emitLeiosAcquisition leiosAcquisitions
          , lfcSystemTime = systemTime
          , lfcMempoolTxs = leiosTxsInMempool mempool
          , -- Each trace names the connection, not which of its registrations.
            lfcTracer =
              contramap
                (fmap (\(MkLeiosPeerLifetimeId connection _registration) -> connection))
                (leiosFetchClientTracer tracers)
          }
    void $
      forkLinkedThread registry "NodeKernel.leiosFetchDecisionLoop" $
        leiosFetchDecisionLoop cfg chainDB btime leiosFetchKernel
    void $
      forkLinkedThread registry "NodeKernel.leiosImmutableTipPruner" $
        leiosImmutableTipPruner
          chainDB
          leiosAnnounceState
          leiosVoteState
          leiosNotifyClientStates
          leiosFetchKernel
    -- Its death takes the node down, as 'leiosFetchAnnouncementFocuser'
    -- requires.
    void $
      forkLinkedThread registry "NodeKernel.leiosFetchAnnouncementFocuser" $
        leiosFetchAnnouncementFocuser leiosFetchKernel
    void $
      forkLinkedThread registry "NodeKernel.leiosFetchCertificateFocuser" $
        leiosFetchCertificateFocuser (atomically nextNewLeiosValidClaims) leiosFetchKernel
    void $
      forkLinkedThread registry "NodeKernel.leiosOfferRelay" $
        leiosOfferRelay nextLeiosAcquisition leiosNotifyLog

    -- The node takes in each endorser block its forge produces, with the header
    -- announcing it, through the handlers an announcement and an endorser block
    -- from a peer go through, with no peer. As for a header ChainSync validated,
    -- the announcement needs no further check: the forge built the header.
    --
    -- Most of that work is done by this worker, so that neither LeiosFetch nor
    -- the LeiosDB can delay the forge adding the ranking block, and so that
    -- cancelling the forge, as when the forging credentials change, cannot
    -- interrupt it: the worker stops only with the node. The forge only accepts
    -- the announcement and queues the endorser block for the worker, in one
    -- transaction. That is merely nice to have: a cancelled forge then never
    -- leaves the node relaying an announcement whose endorser block it does not
    -- take in, which only makes Leios throughput a bit more reliable.
    --
    -- An endorser block still queued when the node stops is never fully
    -- written, though its ranking block may already be in the ChainDB. That
    -- ranking block remains valid without it, and no block will ever certify it:
    -- its announcement still diffuses, but the node offers an endorser block and
    -- its txs only once they are written, so no honest peer will ever offer
    -- either, and so no honest peer can vote on it. A slow (buggy, overwhelmed or
    -- unlucky) LeiosDB widens this window: the worker takes in one endorser
    -- block at a time, waiting for room in the LeiosDB's write queue, where it
    -- can lose every race for a freed slot to the node's other writes, and then
    -- for the write to land.
    --
    -- The queue is unbounded, but receives at most one endorser block per
    -- ranking block the node forges, so it stays stochastically small, unless
    -- the LeiosDB has slowed to a completely unacceptable bottleneck.
    forgedEbs <- newTQueueIO
    void $
      forkLinkedThread registry "NodeKernel.forgedEndorserBlocks" $
        forever $ do
          (anc, forged) <- atomically $ readTQueue forgedEbs
          onForgedLeiosEb leiosFetchKernel anc forged
    let onForgedEb onset hdr leiosView forged = do
          mbValid <- validHeaderAnnouncement systemTime cfg hdr onset leiosView
          -- A forged header announces the endorser block forged with it.
          for_ mbValid $ \valid -> atomically $ do
            void $ onValidAnnouncement leiosAnnounceState valid
            writeTQueue forgedEbs (announcingHeader valid, forged)
    -- Each forging thread adds the keys of its credentials, once it holds
    -- them.
    votingKeys <- newTVarIO []
    void $
      forkLinkedThread registry "NodeKernel.leiosVoting" $
        runLeiosVoting votingEnv (concat <$> readTVar votingKeys)
    void $
      forkLinkedThread registry "NodeKernel.blockForging" $
        blockForgingController
          st
          onForgedEb
          leiosVoteState
          votingKeys
          (LazySTM.takeTMVar blockForgingVar)

    void $
      forkLinkedThread registry "NodeKernel.txCountersThreadV2" $
        txCountersThreadV2
          txDecisionPolicy
          (txSubmissionConfigForVersion maxBound miniProtocolParameters)
          (txCountersTracer tracers)
          (txLogicTracer tracers)
          txCountersVar
          sharedTxStateVar
          peerTxRegistry

    void $
      ensurePerasFlagEnabled
        featureFlags
        (traceWith (perasVoteForgingTracer tracers) TracePerasVotingPerasNotEnabledByNode)
        ( forkLinkedWatcher registry "NodeKernel.perasVoteForging" $
            knownSlotWatcher btime $ \currentSlot _onset ->
              void $
                ensurePerasEnabledInSlot
                  chainDB
                  currentSlot
                  (traceWith (perasVoteForgingTracer tracers) (TracePerasVotingPerasNotEnabledInEraAtSlot currentSlot))
                  ( \roundInfo ->
                      perasVoteForgingController
                        (perasVoteForgingTracer tracers)
                        chainDB
                        systemTime
                        (LazySTM.readTVar perasVoteForgingVar)
                        roundInfo
                  )
        )

    return
      NodeKernel
        { getChainDB = chainDB
        , getLeiosDB = leiosDB
        , getMempool = mempool
        , getTopLevelConfig = cfg
        , getFetchClientRegistry = fetchClientRegistry
        , getKeepAliveRegistry = keepAliveRegistry
        , getFetchMode = readFetchMode blockFetchInterface
        , getGsmState = readTVar varGsmState
        , getChainSyncHandles = varChainSyncHandles
        , getPeerSharingRegistry = peerSharingRegistry
        , getTracers = tracers
        , setBlockForging = \a -> atomically . LazySTM.putTMVar blockForgingVar $! a
        , setPerasVoteForging = \a -> atomically . LazySTM.writeTVar perasVoteForgingVar $! a
        , getPeerSharingAPI = peerSharingAPI
        , getOutboundConnectionsState =
            varOutboundConnectionsState
        , getDiffusionPipeliningSupport
        , getBlockchainTime = btime
        , getPeerTxRegistry = peerTxRegistry
        , getSharedTxStateVar = sharedTxStateVar
        , getTxCountersVar = txCountersVar
        , getTxDecisionPolicy = txDecisionPolicy
        , getTxSubmissionConfig = (`txSubmissionConfigForVersion` miniProtocolParameters)
        , getLeiosNotifyClientStates = leiosNotifyClientStates
        , getLeiosAnnounceState = leiosAnnounceState
        , getLeiosVoteState = leiosVoteState
        , getLeiosNotifyLog = leiosNotifyLog
        , getLeiosFetchKernel = leiosFetchKernel
        }
   where
    blockForgingController ::
      InternalState m remotePeer localPeer blk ->
      (RelativeTime -> Header blk -> StrictMaybe LeiosLedgerView -> ForgedEndorserBlock -> m ()) ->
      VoteState m blk ->
      StrictTVar m [[LeiosSigningKey]] ->
      STM m [MkBlockForging m blk] ->
      m Void
    blockForgingController st onForgedEb voteState votingKeys getBlockForging = go []
     where
      go :: [Thread m Void] -> m Void
      go !forgingThreads = do
        blockForging <- atomically getBlockForging
        traverse_ cancelThread forgingThreads
        atomically $ writeTVar votingKeys []
        blockForging' <-
          traverse
            (forkBlockForging st systemTime preparedForgingLeadSlots onForgedEb voteState votingKeys)
            blockForging
        go blockForging'

castTraceFetchDecision ::
  forall remotePeer blk.
  TraceDecisionEvent remotePeer (HeaderWithTime blk) -> TraceDecisionEvent remotePeer (Header blk)
castTraceFetchDecision = \case
  PeersFetch xs -> PeersFetch (map (fmap (second (map castPoint))) xs)
  PeerStarvedUs peer -> PeerStarvedUs peer

castTraceFetchClientState ::
  forall blk.
  HasHeader (Header blk) =>
  TraceFetchClientState (HeaderWithTime blk) -> TraceFetchClientState (Header blk)
castTraceFetchClientState = mapTraceFetchClientState hwtHeader

{-------------------------------------------------------------------------------
  Internal node components
-------------------------------------------------------------------------------}

data InternalState m addrNTN addrNTC blk = IS
  { tracers :: Tracers m (ConnectionId addrNTN) addrNTC blk
  , cfg :: TopLevelConfig blk
  , registry :: ResourceRegistry m
  , btime :: BlockchainTime m
  , chainDB :: ChainDB m blk
  , leiosDB :: LeiosDbHandle m
  , blockFetchInterface ::
      BlockFetchConsensusInterface
        (ConnectionId addrNTN)
        (HeaderWithTime blk)
        blk
        (BlockFetchClientInterface.MatchedBlock blk)
        m
  , fetchClientRegistry ::
      FetchClientRegistry
        (ConnectionId addrNTN)
        (HeaderWithTime blk)
        blk
        (BlockFetchClientInterface.MatchedBlock blk)
        m
  , keepAliveRegistry :: KeepAliveRegistry (ConnectionId addrNTN) m
  , varChainSyncHandles :: ChainSyncClientHandleCollection (ConnectionId addrNTN) m blk
  , varGsmState :: StrictTVar m GSM.GsmState
  , mempool :: Mempool m blk
  , peerSharingRegistry :: PeerSharingRegistry addrNTN m
  , featureFlags :: Set CardanoFeatureFlag
  }

initInternalState ::
  forall m addrNTN addrNTC blk.
  ( IOLike m
  , SI.MonadTimer m
  , Ord addrNTN
  , Typeable addrNTN
  , RunNode blk
  ) =>
  NodeKernelArgs m addrNTN addrNTC blk ->
  m (InternalState m addrNTN addrNTC blk)
initInternalState
  NodeKernelArgs
    { tracers
    , chainDB
    , leiosDB
    , registry
    , cfg
    , blockFetchSize
    , btime
    , mempoolCapacityOverride
    , mempoolTimeoutConfig
    , gsmArgs
    , getUseBootstrapPeers
    , getDiffusionPipeliningSupport
    , genesisArgs
    , featureFlags
    } = do
    varGsmState <- do
      let GsmNodeKernelArgs{..} = gsmArgs
      gsmState <-
        GSM.initializationGsmState
          (atomically $ ledgerState <$> ChainDB.getCurrentLedger chainDB)
          gsmDurationUntilTooOld
          gsmMarkerFileView
      atomically $ GSM.recordGsmState gsmHasBeenCaughtUp gsmState
      newTVarIO gsmState

    varChainSyncHandles <- atomically newChainSyncClientHandleCollection
    mempool <-
      openMempool
        registry
        (chainDBLedgerInterface chainDB)
        (configLedger cfg)
        mempoolCapacityOverride
        mempoolTimeoutConfig
        (mempoolTracer tracers)

    fetchClientRegistry <- newFetchClientRegistry
    keepAliveRegistry <- newKeepAliveRegistry

    let readFetchMode =
          BlockFetchClientInterface.readFetchModeDefault
            (toConsensusMode $ gnkaLoEAndGDDArgs genesisArgs)
            btime
            (ChainDB.getCurrentChain chainDB)
            getUseBootstrapPeers
            (GSM.gsmStateToLedgerJudgement <$> readTVar varGsmState)
        blockFetchInterface ::
          BlockFetchConsensusInterface
            (ConnectionId addrNTN)
            (HeaderWithTime blk)
            blk
            (BlockFetchClientInterface.MatchedBlock blk)
            m
        blockFetchInterface =
          BlockFetchClientInterface.mkBlockFetchConsensusInterface
            (dbfTracer tracers)
            (configBlock cfg)
            (BlockFetchClientInterface.defaultChainDbView chainDB)
            varChainSyncHandles
            blockFetchSize
            readFetchMode
            getDiffusionPipeliningSupport

    peerSharingRegistry <- newPeerSharingRegistry

    return IS{..}

toConsensusMode :: forall a. LoEAndGDDConfig a -> ConsensusMode
toConsensusMode = \case
  LoEAndGDDDisabled -> PraosMode
  LoEAndGDDEnabled _ -> GenesisMode

-- | Subscribe to the points whose transactions the node acquires from now on, each
-- once.
subscribeAcquiredEbTxs :: IOLike m => LeiosAcquisitions m -> m (STM m LeiosPoint)
subscribeAcquiredEbTxs acquisitions = do
  next <- subscribeLeiosAcquisitions acquisitions
  let nextAcquired =
        next >>= \case
          AcquiredEbTxs point -> pure point
          AcquiredEb{} -> nextAcquired
  pure nextAcquired

forkBlockForging ::
  forall m addrNTN addrNTC blk.
  (IOLike m, SI.MonadTimer m, RunNode blk) =>
  InternalState m addrNTN addrNTC blk ->
  -- | Where preparing a block reads how long it has until the block's slot
  SystemTime m ->
  -- | See 'Ouroboros.Consensus.Node.rnPreparedForgingLeadSlots'.
  PreparationLeadSlots ->
  -- | What 'forge' does with each endorser block it produces, given the
  -- wall-clock onset of the slot it forged it in
  (RelativeTime -> Header blk -> StrictMaybe LeiosLedgerView -> ForgedEndorserBlock -> m ()) ->
  -- | Where preparing a block looks up the certificate the node aggregated
  VoteState m blk ->
  -- | Where the credentials' BLS keys go, for the node's voter
  StrictTVar m [[LeiosSigningKey]] ->
  MkBlockForging m blk ->
  m (Thread m Void)
forkBlockForging IS{..} systemTime preparedForgingLeadSlots onForgedEb voteState votingKeys (MkBlockForging blockForgingM) =
  forkLinkedThread registry label $
    bracket setupBlockForging finalize $
      runForge
        (forgeTracer tracers)
        (forgeStateInfoTracer tracers)
        cfg
        btime
        systemTime
        chainDB
        leiosDB
        mempool
        preparedForgingLeadSlots
        (getLeiosCert voteState)
        onForgedEb
        includePerasCert
 where
  label :: String
  label = "NodeKernel.blockForging"

  setupBlockForging = do
    bf <- blockForgingM
    labelThisThread $ Text.unpack $ forgeLabel bf
    atomically $ modifyTVar votingKeys (getLeiosKeys (Proxy @(BlockProtocol blk)) (canBeLeader bf) :)
    pure bf

  -- Decide if we need to include a Peras certificate in the block we are about
  -- to forge. This is a no-op unless the Peras feature flag is enabled.
  includePerasCert =
    fmap join
      . ensurePerasFlagEnabled
        featureFlags
        (traceWith (perasCertInclusionTracer tracers) TracePerasCertInclusionPerasNotEnabledByNode)
      . perasCertInclusionCheck
        (perasCertInclusionTracer tracers)
        chainDB

-- | The certificate of the endorser block that the block at this point
-- announced, if the node aggregated one.
getLeiosCert ::
  forall m blk.
  (IOLike m, ConvertRawHash blk) =>
  VoteState m blk ->
  Point blk ->
  m (Maybe LeiosCert)
getLeiosCert voteState point = case pointHash point of
  GenesisHash -> pure Nothing
  BlockHash hash -> atomically $ getCertificate voteState (toRankingBlockHash (Proxy @blk) hash)

-- | For the subset of these txs the Mempool currently holds, their bytes as an
-- endorser block references them; and the major protocol version the Mempool
-- validated them all under.
leiosTxsInMempool ::
  IOLike m =>
  Mempool m blk ->
  Set TxHash ->
  m (LeiosMempoolTxs ByteString)
leiosTxsInMempool mempool hashes = do
  MkLeiosMempoolTxs indexed protVer <- atomically $ getLeiosTxIndex mempool
  -- Converted here, so that the peer's thread copies only the requested txs' bytes.
  pure $!
    MkLeiosMempoolTxs (Map.map byteArrayToByteString (Map.restrictKeys indexed hashes)) protVer

{-------------------------------------------------------------------------------
  Leios pruning
-------------------------------------------------------------------------------}

-- | Prune every LeiosNotify client's state, the 'AnnounceState', the
-- 'VoteState''s certificates, and the LeiosFetch state whenever the immutable
-- tip's slot advances.
leiosImmutableTipPruner ::
  (IOLike m, RunNode blk) =>
  ChainDB m blk ->
  AnnounceState m blk ->
  VoteState m blk ->
  StrictTVar m (Map peer (StrictTVar m (LeiosNotifyPeerState blk))) ->
  LeiosFetchKernel m peer' blk ->
  m Void
leiosImmutableTipPruner chainDB announceState voteState notifyStatesVar leiosFetchKernel =
  go (SlotNo 0)
 where
  go prunedSlot = do
    immTipSlot <- atomically $ do
      immLedger <- ChainDB.getImmutableLedger chainDB
      case getTipSlot (ledgerState immLedger) of
        NotOrigin slot
          | prunedSlot < slot -> pure slot
        _ -> retry
    pruneLeiosNotifyToImmTip announceState voteState notifyStatesVar immTipSlot
    pruneLeiosFetchToImmTip leiosFetchKernel immTipSlot
    go immTipSlot

-- | Prune the notify log and votes at their relay deadlines, and each client's
-- vote dedup records at their receive deadlines, every
-- 'leiosDeadlinePrunerInterval'.
leiosDeadlinePruner ::
  IOLike m =>
  SystemTime m ->
  NotifyLog m blk ->
  VoteState m blk ->
  StrictTVar m (Map peer (StrictTVar m (LeiosNotifyPeerState blk))) ->
  m Void
leiosDeadlinePruner systemTime notifyLog voteState notifyStatesVar = forever $ do
  now <- systemTimeCurrent systemTime
  -- Votes first, so that 'recordVote' rejects every vote 'appendNotifyLog' would drop.
  pruneVotes voteState now
  atomically $ pruneNotifyLog notifyLog now
  states <- atomically $ readTVar notifyStatesVar
  -- Bound each transaction to one peer, independently of the peer count.
  for_ states $ \stateVar ->
    atomically $ modifyTVar stateVar (pruneLeiosNotifyPeerVotes now)
  threadDelay (nominalDelay leiosDeadlinePrunerInterval)

-- | How often 'leiosDeadlinePruner' runs, so how long after its deadline the
-- node may still relay a notification. It must stay far below the grace
-- period a downstream peer gives before it rejects one.
leiosDeadlinePrunerInterval :: NominalDiffTime
leiosDeadlinePrunerInterval = 1

{-------------------------------------------------------------------------------
  TxSubmission integration
-------------------------------------------------------------------------------}

getMempoolReader ::
  forall m blk.
  ( LedgerSupportsMempool blk
  , IOLike m
  , HasTxId (GenTx blk)
  ) =>
  Mempool m blk ->
  TxSubmissionMempoolReader (GenTxId blk) (Validated (GenTx blk)) TicketNo m
getMempoolReader mempool =
  MempoolReader.TxSubmissionMempoolReader
    { mempoolZeroIdx = zeroTicketNo
    , mempoolGetSnapshot = convertSnapshot <$> getSnapshot mempool
    }
 where
  convertSnapshot ::
    MempoolSnapshot blk ->
    MempoolReader.MempoolSnapshot (GenTxId blk) (Validated (GenTx blk)) TicketNo
  convertSnapshot
    MempoolSnapshot
      { snapshotTxsAfter
      , snapshotLookupTx
      , snapshotHasTx
      } =
      MempoolReader.MempoolSnapshot
        { mempoolTxIdsAfter = \idx ->
            [ ( txId (txForgetValidated tx)
              , idx'
              , txWireSize $ txForgetValidated tx
              )
            | (tx, idx', _msr) <- snapshotTxsAfter idx
            ]
        , mempoolLookupTx = snapshotLookupTx
        , mempoolHasTx = snapshotHasTx
        }

getMempoolWriter ::
  forall blk m.
  ( LedgerSupportsMempool blk
  , IOLike m
  , HasTxId (GenTx blk)
  ) =>
  Mempool m blk ->
  TxSubmissionMempoolWriter (GenTxId blk) (GenTx blk) TicketNo m ()
getMempoolWriter mempool =
  Inbound.TxSubmissionMempoolWriter
    { Inbound.txId = txId
    , mempoolAddTxs = \txs ->
        partitionTxIds <$> addTxs mempool txs
    }
 where
  partitionTxIds ::
    [MempoolAddTxResult blk] -> ([TxId (GenTx blk)], [(TxId (GenTx blk), ())])
  partitionTxIds = partitionEithers . map getTxId

  getTxId :: MempoolAddTxResult blk -> Either (TxId (GenTx blk)) (TxId (GenTx blk), ())
  getTxId = \case
    MempoolTxAdded tx _ -> Left $ txId (txForgetValidated tx)
    MempoolTxRejected tx _reason -> Right $ (txId tx, ())

{-------------------------------------------------------------------------------
  PeerSelection integration
-------------------------------------------------------------------------------}

-- | Retrieve the peers registered in the current chain/ledger state by
-- descending stake.
--
-- For example, for Shelley, this will return the stake pool relays ordered by
-- descending stake.
--
-- Only returns a 'Just' when the given predicate returns 'True'. This predicate
-- can for example check whether the slot of the ledger state is older or newer
-- than some slot number.
--
-- We don't use the ledger state at the tip of the chain, but the ledger state
-- @k@ blocks back, i.e., at the tip of the immutable chain, because any stake
-- pools registered in that ledger state are guaranteed to be stable. This
-- justifies merging the future and current stake pools.
getPeersFromCurrentLedger ::
  (IOLike m, LedgerSupportsPeerSelection blk) =>
  NodeKernel m addrNTN addrNTC blk ->
  (LedgerState blk EmptyMK -> Bool) ->
  STM m (Maybe [(PoolStake, NonEmpty LedgerRelayAccessPoint)])
getPeersFromCurrentLedger kernel p = do
  immutableLedger <-
    ledgerState <$> ChainDB.getImmutableLedger (getChainDB kernel)
  return $ do
    guard (p immutableLedger)
    return $
      map (second (fmap stakePoolRelayAccessPoint)) $
        force $
          getPeers immutableLedger

-- | Like 'getPeersFromCurrentLedger' but with a \"after slot number X\"
-- condition.
getPeersFromCurrentLedgerAfterSlot ::
  forall m blk addrNTN addrNTC.
  ( IOLike m
  , LedgerSupportsPeerSelection blk
  , UpdateLedger blk
  ) =>
  NodeKernel m addrNTN addrNTC blk ->
  SlotNo ->
  STM m (Maybe [(PoolStake, NonEmpty LedgerRelayAccessPoint)])
getPeersFromCurrentLedgerAfterSlot kernel slotNo =
  getPeersFromCurrentLedger kernel afterSlotNo
 where
  afterSlotNo :: LedgerState blk mk -> Bool
  afterSlotNo st =
    case ledgerTipSlot st of
      Origin -> False
      NotOrigin tip -> tip > slotNo

-- | Retrieve the slot of the immutable tip
getImmTipSlot ::
  ( IOLike m
  , UpdateLedger blk
  ) =>
  NodeKernel m addrNTN addrNTC blk ->
  STM m (WithOrigin SlotNo)
getImmTipSlot kernel =
  getTipSlot
    <$> ChainDB.getImmutableLedger (getChainDB kernel)

{-------------------------------------------------------------------------------
  Peras
-------------------------------------------------------------------------------}

-- | Execute the first action `m ()` if the Peras feature flag is disabled,
-- otherwise executes the second action `m a` instead.
ensurePerasFlagEnabled ::
  IOLike m =>
  Set CardanoFeatureFlag ->
  m () ->
  m a ->
  m (Maybe a)
ensurePerasFlagEnabled featureFlags actionIfDisabled actionIfEnabled =
  if PerasFlag `Set.member` featureFlags
    then Just <$> actionIfEnabled
    else do
      actionIfDisabled
      pure Nothing

-- | Execute the first action `m ()` if Peras is disabled in a given slot, or
-- executes the second action `((PerasRoundNo, Word64) -> m a)` if Peras is
-- enabled.
--
-- The second action receives the Peras round number corresponding to
-- the given slot, as well as the slot offset within that round.
ensurePerasEnabledInSlot ::
  ( IOLike m
  , HasHardForkHistory blk
  ) =>
  ChainDB m blk ->
  SlotNo ->
  m () ->
  ((PerasRoundNo, Word64) -> m a) ->
  m (Maybe a)
ensurePerasEnabledInSlot chainDB currentSlot actionIfDisabled f = do
  getPerasRoundInfoForSlot >>= \case
    PerasEnabled roundInfo -> Just <$> f roundInfo
    NoPerasEnabled -> actionIfDisabled >> pure Nothing
 where
  getPerasRoundInfoForSlot =
    atomically
      ( runQueryWithContextHandle
          (ChainDB.getTimeResolutionContextHandle chainDB)
          (slotToPerasRoundNo' currentSlot)
      )
      >>= either throwIO pure

-- | Decide if we need to include a Peras certificate in the block we are
-- forging in the current slot.
perasCertInclusionCheck ::
  forall m blk.
  ( IOLike m
  , HasHardForkHistory blk
  ) =>
  Tracer m (TracePerasCertInclusionEvent blk) ->
  ChainDB m blk ->
  SlotNo ->
  m (Maybe (PerasCert blk))
perasCertInclusionCheck certInclusionTracer chainDB currentSlot = do
  (mbPerasCert, traceEvent) <-
    atomically $ do
      mbRoundInfo <-
        runQueryWithContextHandle
          (ChainDB.getTimeResolutionContextHandle chainDB)
          (slotToPerasRoundNo' currentSlot)
      case mbRoundInfo of
        Left pastHorizon -> do
          pure (Nothing, TracePerasCertInclusionPastHorizonException currentSlot (show pastHorizon))
        Right HF.NoPerasEnabled -> do
          pure (Nothing, TracePerasCertInclusionPerasNotEnabledInEraAtSlot currentSlot)
        Right (HF.PerasEnabled (currentRoundNo, _slotsInRound)) -> do
          certInclusionDecision <-
            ChainDB.needCertWithHandle
              (ChainDB.getPerasCertInclusionViewHandle chainDB)
              currentRoundNo
          case certInclusionDecision of
            Left err -> do
              pure (Nothing, TracePerasCertInclusionError currentSlot err)
            Right Nothing -> do
              pure (Nothing, TracePerasCertInclusionNoCertToInclude currentSlot)
            Right (Just decision) -> do
              let tr = TracePerasCertInclusionRulesDecision currentSlot currentRoundNo decision
              case decision of
                DoNotIncludeCert _evidence ->
                  pure (Nothing, tr)
                IncludeCert _evidence cert ->
                  pure (Just (vpcCert (forgetArrivalTime cert)), tr)

  traceWith certInclusionTracer traceEvent
  pure mbPerasCert

-- | Forge a Peras vote if we are eligible to do so in the current round.
perasVoteForgingController ::
  forall m blk.
  ( IOLike m
  , BlockSupportsPeras blk
  ) =>
  Tracer m (TracePerasVoteForgingEvent blk) ->
  ChainDB m blk ->
  SystemTime m ->
  STM m (Maybe (PerasVoteForging m blk)) ->
  (PerasRoundNo, Word64) ->
  m ()
perasVoteForgingController
  perasVoteForgingTracer
  chainDB
  systemTime
  mbPerasVoteForgingM
  (roundNo, slotInRound)
    | slotInRound /= 0 =
        -- The controller is only active in the first slot of each round.
        traceVoteForging $ TracePerasVotingNoVoteAfterFirstSlotInRound roundNo slotInRound
    | otherwise = do
        -- Run all STM computations in the same transaction.
        (mbPerasVote, perasVoteForgingEvents) <-
          atomically $
            -- 1) Check if we have the credentials to forge a Peras vote.
            mbPerasVoteForgingM >>= \case
              Nothing -> do
                pure
                  ( Nothing
                  , [TracePerasVotingNoForgingCredentials roundNo]
                  )
              Just perasVoteForging -> do
                -- 2) Check if the voting rules state that we should vote, and if so, for which block.
                let perasVotingViewHandle = ChainDB.getPerasVotingViewHandle chainDB
                ChainDB.isPerasVotingAllowedWithHandle perasVotingViewHandle roundNo >>= \case
                  Left err ->
                    pure
                      ( Nothing
                      , [TracePerasVotingViewError roundNo err]
                      )
                  Right decision@(NoVote _evidence) ->
                    pure
                      ( Nothing
                      , [TracePerasVotingRulesDecision roundNo decision]
                      )
                  Right decision@(Vote _evidence candidateBlock) -> do
                    -- 3) Forge the vote if we are eligible w.r.t. the voting committee in this round.
                    let resolverHandle = ChainDB.getPerasEpochContextResolverHandle chainDB
                    forgeVoteIfEligible perasVoteForging resolverHandle roundNo candidateBlock >>= \case
                      Nothing ->
                        pure
                          ( Nothing
                          ,
                            [ TracePerasVotingRulesDecision roundNo decision
                            , TracePerasVotingNotAVoterInRound roundNo
                            ]
                          )
                      Just vote ->
                        pure
                          ( Just vote
                          ,
                            [ TracePerasVotingRulesDecision roundNo decision
                            , TracePerasVotingForgedVote roundNo vote
                            ]
                          )

        -- Trace the event computed within the STM transaction
        traverse_ traceVoteForging perasVoteForgingEvents

        -- If we forged a vote in this round, then we need to add it to the vote DB
        forM_ mbPerasVote $ \vote -> do
          tickedVote <- addArrivalTime systemTime vote
          (addVoteResult, mbChainSelOutcome) <- ChainDB.addPerasVoteSync chainDB tickedVote
          traceVoteForging $ TracePerasVotingAddVoteResult roundNo addVoteResult
          traverse_ traceVoteForging (TracePerasVotingAddCertChainSelOutcome roundNo <$> mbChainSelOutcome)
   where
    traceVoteForging :: TracePerasVoteForgingEvent blk -> m ()
    traceVoteForging = traceWith perasVoteForgingTracer
