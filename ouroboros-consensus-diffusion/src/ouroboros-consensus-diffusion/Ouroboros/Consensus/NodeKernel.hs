{-# LANGUAGE BangPatterns #-}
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
import Cardano.Base.FeatureFlags (CardanoFeatureFlag)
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
import qualified Control.Concurrent.Class.MonadSTM as LazySTM
import qualified Control.Concurrent.Class.MonadSTM.Strict as StrictSTM
import Control.DeepSeq (force)
import Control.Monad
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.Monad.Except (runExcept)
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
import Data.Void (Void, absurd)
import Data.Word (Word64)
import Ouroboros.Consensus.Block hiding (blockMatchesHeader)
import Ouroboros.Consensus.BlockchainTime
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Forecast (forecastAt, forecastFor)
import Ouroboros.Consensus.Genesis.Governor (gddWatcher)
import Ouroboros.Consensus.HeaderValidation
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Ledger.SupportsPeerSelection
import Ouroboros.Consensus.Ledger.SupportsProtocol (LedgerSupportsProtocol (..))
import Ouroboros.Consensus.Leios.Acquisitions
  ( LeiosAcquisition (..)
  , LeiosAcquisitions (..)
  )
import Ouroboros.Consensus.Leios.AdaptiveEndorsements
  ( LeiosAdaptiveEbConfig
  , runAdaptiveEndorsements
  )
import Ouroboros.Consensus.Leios.AnnounceState
  ( AnnounceState
  , newAnnounceState
  , onValidAnnouncement
  )
import Ouroboros.Consensus.Leios.Cert (LeiosClaim)
import Ouroboros.Consensus.Leios.FreshBytes
  ( addAdopted
  , addFresh
  , closureCredit
  , freshMaxBytesFromView
  , maxBlockBodyBytes
  , newFreshBytes
  , newestFirst
  , readFreshBytes
  )
import Ouroboros.Consensus.Leios.NotifyLog
  ( NotifyLog
  , leiosOfferRelay
  , newNotifyLog
  , pruneNotifyLog
  )
import Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , LeiosLedgerView (..)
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
  , LeiosPoint (..)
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
  , maxAnnouncementAgeSend
  , validHeaderAnnouncement
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.State
  ( LeiosNotifyPeerState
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
import Ouroboros.Consensus.NodeKernel.Forge (forge, lookedAheadSlot, prepareForging)
import Ouroboros.Consensus.Protocol.Abstract
import Ouroboros.Consensus.Storage.ChainDB.API
  ( ChainDB
  )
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
import Ouroboros.Consensus.Util.EarlyExit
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
import Ouroboros.Network.SizeInBytes (SizeInBytes (..))
import Ouroboros.Network.TxSubmission.Inbound.V1
  ( TxSubmissionInitDelay
  , TxSubmissionMempoolWriter
  )
import qualified Ouroboros.Network.TxSubmission.Inbound.V1 as Inbound
import Ouroboros.Network.TxSubmission.Inbound.V2
  ( TxDecisionPolicy
  , TxSubmissionConfig
  )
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
  , getFreshBytes :: STM m Int
  -- ^ The bytes the chain has freshly announced (see
  -- 'Ouroboros.Consensus.Leios.FreshBytes'), read by diffusion's egress credit.
  , getFreshMaxBytes :: STM m Int
  -- ^ The most bytes one announcement can carry under the parameters one
  -- slot past the tip ('freshMaxBytesOf'): sizes diffusion's egress credit
  -- buckets. Read from a variable the kernel keeps current, since diffusion
  -- asks at every charge.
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
  , preparedForgingLeadSlots :: Word
  , leiosAdaptiveEb :: Maybe LeiosAdaptiveEbConfig
  -- ^ Scale the endorser blocks this node forges down after announcements
  -- miss their quorum; 'Nothing' forges them at the capacity the protocol
  -- allows.
  -- ^ How many slots before a slot the node leads it starts preparing the block.
  , miniProtocolParameters :: MiniProtocolParameters
  , blockFetchConfiguration :: BlockFetchConfiguration
  , keepAliveRng :: StdGen
  , gsmArgs :: GsmNodeKernelArgs m blk
  , getUseBootstrapPeers :: STM m UseBootstrapPeers
  , peerSharingRng :: StdGen
  , txTierRng :: StdGen
  -- ^ Seeds the inbound tx-submission registry: the coin that draws which
  -- inbound peers are polled for txids at full speed, and the peers' jitter.
  -- An independent split of the node generator, like 'peerSharingRng'.
  , txSubmissionInitDelay :: TxSubmissionInitDelay
  , publicPeerSelectionStateVar ::
      StrictSTM.StrictTVar m (PublicPeerSelectionState addrNTN)
  , genesisArgs :: GenesisNodeKernelArgs m blk
  , getDiffusionPipeliningSupport :: DiffusionPipeliningSupport
  }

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
    , leiosAdaptiveEb
    , blockFetchSize
    } = do
    -- using a lazy 'TVar', 'BlockForging' does not have a 'NoThunks' instance.
    blockForgingVar :: LazySTM.TMVar m [MkBlockForging m blk] <- LazySTM.newTMVarIO []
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
    -- fast by standing: a local root, as the governor's public state says,
    -- asked by the counters thread once a sweep and by each joining peer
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
    -- Likewise for the closures' egress credit, read once 'freshBytes' exists.
    nextClosureAcquisition <- subscribeLeiosAcquisitions leiosAcquisitions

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
        leiosDeadlinePruner systemTime leiosNotifyLog leiosVoteState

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
    readEbCapacityScale <- case leiosAdaptiveEb of
      Nothing -> pure (pure 1)
      Just aebCfg -> do
        scaleVar <- newTVarIO 1
        void $
          forkLinkedThread registry "NodeKernel.leiosAdaptiveEndorsements" $
            runAdaptiveEndorsements
              (leiosAdaptiveEbTracer tracers)
              aebCfg
              cfg
              chainDB
              leiosVoteState
              ((== GSM.CaughtUp) <$> readTVar varGsmState)
              scaleVar
        pure (readTVar scaleVar)
    void $
      forkLinkedThread registry "NodeKernel.blockForging" $
        blockForgingController
          st
          onForgedEb
          votingEnv
          readEbCapacityScale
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

    -- Each newly adopted block refills the egress credit by its size and the
    -- size of the endorser block its header announces, once and while fresh
    -- (see 'Ouroboros.Consensus.Leios.FreshBytes'), by the slot onset chain
    -- selection already attached to its header. Starts at the tip, so a
    -- restart refills nothing.
    freshBytes <-
      newFreshBytes (maxAnnouncementAgeSend leiosAnnouncementAgeLimits) . AF.headSlot
        =<< atomically (ChainDB.getCurrentChain chainDB)
    void $
      forkLinkedWatcher registry "NodeKernel.freshBytes" $
        Watcher
          { wFingerprint = AF.headPoint
          , wInitial = Nothing
          , wReader = ChainDB.getCurrentChainWithTime chainDB
          , wNotify = \chain -> do
              now <- systemTimeCurrent systemTime
              let ebBytes hdr =
                    maybe 0 (fromIntegral . announcementEbSize) $
                      getLeiosAnnouncement
                        (Proxy @(BlockProtocol blk))
                        (validateView (configBlock cfg) hdr)
                  aged HeaderWithTime{hwtHeader = hdr, hwtSlotRelativeTime = onset} =
                    ( blockSlot hdr
                    , now `diffRelTime` onset
                    , fromIntegral (getSizeInBytes (blockFetchSize hdr)) + ebBytes hdr
                    )
              atomically $ addAdopted freshBytes (map aged (newestFirst chain))
          }
    -- Each endorser block body the node first holds refills it by its
    -- closure's size, once and while fresh ('closureCredit'): LeiosFetch
    -- emits 'AcquiredEb' once per point, and never for a point held at start.
    void $
      forkLinkedThread registry "NodeKernel.freshClosureBytes" $
        forever $
          atomically nextClosureAcquisition >>= \case
            AcquiredEb _point _bodySize closure from -> do
              now <- systemTimeCurrent systemTime
              atomically $
                addFresh freshBytes $
                  closureCredit
                    (maxAnnouncementAgeSend leiosAnnouncementAgeLimits)
                    now
                    from
                    closure
            AcquiredEbTxs{} -> pure ()

    -- The most one announcement can carry follows the ledger: a parameter
    -- change arrives with a block, so it is recomputed when the ledger's tip
    -- moves, not at each of diffusion's reads.
    freshMaxBytesVar <-
      newTVarIO . freshMaxBytesOf (configLedger cfg) . ledgerState
        =<< atomically (ChainDB.getCurrentLedger chainDB)
    void $
      forkLinkedWatcher registry "NodeKernel.freshMaxBytes" $
        Watcher
          { wFingerprint = ledgerTipPoint . ledgerState
          , wInitial = Nothing
          , wReader = ChainDB.getCurrentLedger chainDB
          , wNotify = \ledger -> atomically $ do
              -- Only a change is written: the egress rule reads it in
              -- transactions of its own.
              let new = freshMaxBytesOf (configLedger cfg) (ledgerState ledger)
              old <- readTVar freshMaxBytesVar
              when (new /= old) $ writeTVar freshMaxBytesVar new
          }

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
        , getFreshBytes = readFreshBytes freshBytes
        , getFreshMaxBytes = readTVar freshMaxBytesVar
        }
   where
    blockForgingController ::
      InternalState m remotePeer localPeer blk ->
      (RelativeTime -> Header blk -> StrictMaybe LeiosLedgerView -> ForgedEndorserBlock -> m ()) ->
      VotingEnv m blk ->
      STM m Rational ->
      STM m [MkBlockForging m blk] ->
      m Void
    blockForgingController st onForgedEb votingEnv readEbCapacityScale getBlockForging = do
      votingKeys <- newTVarIO []
      let go :: [Thread m Void] -> Maybe (Thread m ()) -> m Void
          go !forgingThreads voting = do
            blockForging <- atomically getBlockForging
            traverse_ cancelThread forgingThreads
            traverse_ cancelThread voting
            atomically $ writeTVar votingKeys []
            blockForging' <-
              traverse
                ( forkBlockForging
                    st
                    preparedForgingLeadSlots
                    readEbCapacityScale
                    onForgedEb
                    (votingVoteState votingEnv)
                    votingKeys
                )
                blockForging
            voting' <-
              forkLinkedThread registry "NodeKernel.leiosVoting" $ do
                -- Each forging thread adds the keys of its credentials, once
                -- it holds them.
                keysPerCredentials <- atomically $ do
                  keys <- readTVar votingKeys
                  check (length keys == length blockForging)
                  pure keys
                case concat keysPerCredentials of
                  -- Nothing to vote with.
                  [] -> pure ()
                  keys -> absurd <$> runLeiosVoting votingEnv keys
            go blockForging' (Just voting')
      go [] Nothing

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
  (IOLike m, RunNode blk) =>
  InternalState m addrNTN addrNTC blk ->
  -- | How many slots before a slot the node leads it starts preparing the block.
  Word ->
  -- | The share of the protocol's endorser-block capacity to forge with.
  STM m Rational ->
  -- | What 'forge' does with each endorser block it produces, given the
  -- wall-clock onset of the slot it forged it in
  (RelativeTime -> Header blk -> StrictMaybe LeiosLedgerView -> ForgedEndorserBlock -> m ()) ->
  -- | Where 'forge' looks up the certificate the node aggregated
  VoteState m blk ->
  -- | Where the credentials' BLS keys go, for the node's voter
  StrictTVar m [[LeiosSigningKey]] ->
  MkBlockForging m blk ->
  m (Thread m Void)
forkBlockForging IS{..} preparedForgingLeadSlots readEbCapacityScale onForgedEb voteState votingKeys (MkBlockForging blockForgingM) = do
  varLookedAhead <- uncheckedNewTVarM Map.empty
  forkLinkedWatcherAllocate
    registry
    label
    blockForgingMLabel
    finalize
    ( \bf -> knownSlotWatcher btime $
        \currentSlot slotOnset -> do
          lookedAhead <- atomically $ do
            found <- readTVar varLookedAhead
            writeTVar varLookedAhead (snd (Map.split currentSlot found))
            pure (Map.lookup currentSlot found)
          withEarlyExit_ $
            forge
              (forgeTracer tracers)
              (forgeStateInfoTracer tracers)
              cfg
              chainDB
              mempool
              bf
              (getLeiosCert bf)
              (onForgedEb slotOnset)
              lookedAhead
              currentSlot
          -- Then look the lead time ahead, preparing a block for that slot
          -- until it begins if the node leads it.
          traverse_
            (\found -> atomically $ modifyTVar varLookedAhead (Map.insert (lookedAheadSlot found) found))
            =<< prepareForging
              (forgeTracer tracers)
              cfg
              btime
              chainDB
              leiosDB
              mempool
              bf
              (getLeiosCert bf)
              preparedForgingLeadSlots
              readEbCapacityScale
              currentSlot
    )
 where
  getLeiosCert bf =
    getLeiosCertToForge
      (TraceLabelCreds (forgeLabel bf) >$< forgeTracer tracers)
      chainDB
      voteState

  label :: String
  label = "NodeKernel.blockForging"

  blockForgingMLabel = do
    bf <- blockForgingM
    labelThisThread $ Text.unpack $ forgeLabel bf
    atomically $ modifyTVar votingKeys (getLeiosKeys (Proxy @(BlockProtocol blk)) (canBeLeader bf) :)
    pure bf

-- | The certificate of the endorser block that the block at this point
-- announced, if the node aggregated one and holds the endorser block's
-- closure. ChainSel parks a block that certifies a closure the node does not
-- hold.
--
-- If there is no certificate, this traces why.
getLeiosCertToForge ::
  forall m blk.
  (IOLike m, ConvertRawHash blk) =>
  Tracer m (TraceForgeEvent blk) ->
  ChainDB m blk ->
  VoteState m blk ->
  RealPoint blk ->
  LeiosAnnouncement ->
  m (Maybe LeiosCert)
getLeiosCertToForge tracer chainDB voteState announcingPoint announcement = do
  result <- atomically $ do
    acquired <- ChainDB.getIsLeiosClosureAcquired chainDB
    if acquired point
      then
        maybe (Left $ TraceForgeNoLeiosCert announcingPoint) Right
          <$> getCertificate voteState (toRankingBlockHash (Proxy @blk) announcingHash)
      else pure $ Left $ TraceForgeLeiosClosureNotAcquired point
  case result of
    Left event -> Nothing <$ traceWith tracer event
    Right cert -> pure $ Just cert
 where
  RealPoint announcingSlot announcingHash = announcingPoint
  point = MkLeiosPoint announcingSlot (announcementEbHash announcement)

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

-- | Prune what the node holds only until the immutable tip passes it, each time
-- the immutable tip's slot advances: every LeiosNotify client's state, the
-- 'AnnounceState', the 'VoteState''s certificates, and the LeiosFetch state.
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
          | prunedSlot < slot -> do
              pruneLeiosNotifyToImmTip announceState voteState notifyStatesVar slot
              pure slot
        _ -> retry
    pruneLeiosFetchToImmTip leiosFetchKernel immTipSlot
    go immTipSlot

-- | Prune what the node relays only until a deadline, the notify log and the
-- votes, every 'leiosDeadlinePrunerInterval'.
leiosDeadlinePruner ::
  IOLike m =>
  SystemTime m ->
  NotifyLog m blk ->
  VoteState m blk ->
  m Void
leiosDeadlinePruner systemTime notifyLog voteState = forever $ do
  now <- systemTimeCurrent systemTime
  -- Votes first, so that 'recordVote' rejects every vote 'appendNotifyLog' would drop.
  pruneVotes voteState now
  atomically $ pruneNotifyLog notifyLog now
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

-- | 'freshMaxBytesFromView' under the parameters one slot past the ledger's
-- tip; the block body alone when the view cannot be forecast. A function of
-- the ledger state alone, so the kernel recomputes it only when that changes.
freshMaxBytesOf ::
  forall blk mk.
  LedgerSupportsProtocol blk =>
  LedgerConfig blk ->
  LedgerState blk mk ->
  Int
freshMaxBytesOf cfg st =
  case runExcept (forecastFor forecast slot) of
    Right lv -> freshMaxBytesFromView (Proxy @(BlockProtocol blk)) lv
    Left _ -> maxBlockBodyBytes
 where
  forecast = ledgerViewForecastAt cfg st
  slot = withOrigin (SlotNo 0) succ (forecastAt forecast)
