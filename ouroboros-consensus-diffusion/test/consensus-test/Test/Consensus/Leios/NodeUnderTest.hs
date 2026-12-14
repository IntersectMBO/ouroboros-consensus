{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeApplications #-}

-- | One real node, the node under test, and a mocked environment around it.
--
-- The node is built by the node's own 'initNodeKernel' over a ChainDB on a
-- mocked filesystem, so the code under test is the node's, not a
-- reimplementation of it. Its block is 'LeiosTestBlock'. It forges only if the
-- test calls 'setBlockForging'.
--
-- The node's node-to-node applications and the versions it offers them at are
-- built by the node's own 'mkNodeToNodeApps' and
-- 'mkNodeToNodeInitiatorResponderVersions', as a running node builds them. Its
-- node-to-client applications are built by the node's own 'NTC.mkApps', over
-- typed messages rather than bytes.
--
-- Everything outside the node is the test's: the environment runs the other
-- end of each of the node's connections itself.
module Test.Consensus.Leios.NodeUnderTest
  ( Blk
  , NodeUnderTest (..)
  , NodeUnderTestConfig (..)
  , NodeToClientApps
  , NodeVersions
  , PeerAddr (..)
  , Seeds (..)
  , addBlocks
  , addBlocksAfter
  , decodePeerAddr
  , encodePeerAddr
  , nodeVersionData
  , nodeSystemTime
  , slotOnset
  , defaultNodeUnderTestConfig
  , maxEbBodySize
  , withJumpingNode
  , withNode
  , withNodeAgeLimits
  , withNodeCommittee
  , withNodeForecastingOnly
  , withNodeObservingClaims
  , withNodeOverObservingClaims
  , withNodeOver
  , withNodeOverDBs
  , withNodeOverDBsAfterUncleanShutdown
  , withNodeTracers
  , withNodeUnderTest
  ) where

import Cardano.Crypto.Leios (LeiosCommittee)
import Cardano.Ledger.BaseTypes (Milliseconds32 (..), UnitInterval, knownNonZeroBounded)
import Cardano.Network.Diffusion.Configuration
  ( defaultChainSyncIdleTimeout
  )
import Cardano.Network.NodeToNode.Version
  ( DiffusionMode (..)
  , NodeToNodeVersion
  , NodeToNodeVersionData
  , getLocalPerasSupport
  )
import Cardano.Network.PeerSelection.Bootstrap (UseBootstrapPeers (..))
import Cardano.Network.PeerSelection.PeerTrustable (PeerTrustable)
import qualified Codec.CBOR.Decoding as CBOR
import qualified Codec.CBOR.Encoding as CBOR
import Codec.Serialise (Serialise (..))
import Control.DeepSeq (NFData)
import Control.Monad.IOSim (IOSim)
import Control.Monad.State.Strict (evalState, state)
import Control.ResourceRegistry (ResourceRegistry, withRegistry)
import Control.Tracer (nullTracer)
import Data.ByteString.Lazy (ByteString)
import Data.Hashable (Hashable)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (SJust, SNothing))
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Network.Mux as Mux
import Network.TypedProtocol.Codec (AnyMessage)
import qualified Network.TypedProtocol.Stateful.Codec as Stateful
import Ouroboros.Consensus.Block (Point, SlotNo (..), WithOrigin (..), blockSlot, getHeader)
import Ouroboros.Consensus.BlockchainTime
  ( BackoffDelay (..)
  , BlockchainTime
  , HardForkBlockchainTimeArgs (..)
  , RelativeTime (..)
  , SystemTime
  , hardForkBlockchainTime
  , slotLengthFromSec
  )
import Ouroboros.Consensus.BlockchainTime.WallClock.Default (defaultSystemTime)
import Ouroboros.Consensus.Config
  ( DiffusionPipeliningSupport (..)
  , SecurityParam (..)
  , TopLevelConfig
  , configBlock
  , configLedger
  )
import Ouroboros.Consensus.Config.SupportsNode (getNetworkMagic, getSystemStart)
import qualified Ouroboros.Consensus.HardFork.History as HardFork
import Ouroboros.Consensus.HeaderValidation (certRbInfo)
import Ouroboros.Consensus.Ledger.Extended (ledgerState)
import Ouroboros.Consensus.Ledger.Query (Query)
import Ouroboros.Consensus.Ledger.SupportsMempool (ApplyTxErr, GenTxId, LocalTxMonitorTx)
import Ouroboros.Consensus.Leios.Acquisitions (LeiosAcquisitions, newLeiosAcquisitions)
import Ouroboros.Consensus.Leios.Cert (LeiosClaim)
import Ouroboros.Consensus.Leios.NewValidClaims
  ( NewLeiosValidClaims (..)
  , ignoreNewLeiosValidClaim
  , mkNewLeiosValidClaims
  )
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement, LeiosLedgerView (..))
import Ouroboros.Consensus.Leios.Types (BytesSize)
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client
  ( CSJConfig (..)
  , CSJEnabledConfig (..)
  )
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client.HistoricityCheck as HistoricityCheck
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client.InFutureCheck as InFutureCheck
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel (withLeiosFetchWorkers)
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( LeiosAnnouncementAgeLimits
  , defaultLeiosAnnouncementAgeLimits
  )
import qualified Ouroboros.Consensus.Network.NodeToClient as NTC
import qualified Ouroboros.Consensus.Network.NodeToNode as NTN
import Ouroboros.Consensus.Node
  ( TxSubmissionLogic (..)
  , delaySnapshotsOnceCaughtUp
  , mkNodeKernelArgs
  , mkNodeToNodeApps
  , mkNodeToNodeInitiatorResponderVersions
  , nodeKernelArgsEnforceInvariants
  , openChainDB
  , stdVersionDataNTN
  )
import Ouroboros.Consensus.Node.ExitPolicy (NodeToNodeInitiatorResult)
import qualified Ouroboros.Consensus.Node.GSM as GSM
import Ouroboros.Consensus.Node.Genesis
  ( GenesisConfig (..)
  , disableGenesisConfig
  , mkGenesisNodeKernelArgs
  )
import Ouroboros.Consensus.Node.NetworkProtocolVersion
  ( BlockNodeToNodeVersion
  , supportedNodeToNodeVersions
  )
import Ouroboros.Consensus.Node.Tracers (Tracers, nullTracers)
import Ouroboros.Consensus.NodeKernel
  ( NodeKernel
  , NodeKernelArgs (..)
  , PreparationLeadSlots (..)
  , getLeiosFetchKernel
  , initNodeKernel
  , newNodeLeiosTxCache
  )
import Ouroboros.Consensus.Storage.ChainDB.API (ChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Storage.ChainDB.API.Types.InvalidBlockPunishment (noPunishment)
import qualified Ouroboros.Consensus.Storage.ChainDB.Impl.Args as ChainDB
import Ouroboros.Consensus.Storage.LedgerDB.V2.InMemory (mkInMemoryArgs)
import Ouroboros.Consensus.Storage.LeiosDB (LeiosDbHandle, newLeiosDBInMemory)
import Ouroboros.Consensus.Storage.LeiosDB.Cache (withCacheRetirement)
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.Block (Serialised, Tip)
import Ouroboros.Network.ConnectionId (ConnectionId)
import qualified Ouroboros.Network.Diffusion.Policies as Diffusion
import Ouroboros.Network.Hashable (mkUnsafeSalt)
import Ouroboros.Network.Mux (OuroborosBundleWithExpandedCtx)
import Ouroboros.Network.PeerSelection.Governor.Types
  ( makePublicPeerSelectionStateVar
  )
import Ouroboros.Network.PeerSelection.PeerMetric (newPeerMetric)
import Ouroboros.Network.PeerSelection.PeerSharing (PeerSharing (..))
import Ouroboros.Network.Protocol.ChainSync.Type (ChainSync)
import Ouroboros.Network.Protocol.Handshake.Version (Versions)
import Ouroboros.Network.Protocol.LocalStateQuery.Type (LocalStateQuery)
import qualified Ouroboros.Network.Protocol.LocalStateQuery.Type as LocalStateQuery
import Ouroboros.Network.Protocol.LocalTxMonitor.Type (LocalTxMonitor)
import Ouroboros.Network.Protocol.LocalTxSubmission.Type (LocalTxSubmission)
import Ouroboros.Network.TxSubmission.Inbound.V1 (TxSubmissionInitDelay (..))
import System.FS.API (SomeHasFS (..))
import System.FS.API.Types (mkFsPath)
import System.FS.Sim.MockFS (MockFS)
import System.FS.Sim.STM (simHasFS)
import System.Random (StdGen, mkStdGen, random, splitGen)
import Test.Consensus.Leios.Committee (testCommittee, testQuorumStakeThreshold)
import Test.Consensus.Leios.TestBlock
import Test.Util.ChainDB (NodeDBs (..), emptyNodeDBs)
import Test.Util.FS.Subdirectory (subdirectoryHasFS)
import Test.Util.Orphans.IOLike ()

type Blk = LeiosTestBlock

-- | What a test can vary about the node.
data NodeUnderTestConfig = NodeUnderTestConfig
  { nodeConfigSecurityParam :: SecurityParam
  , nodeConfigLedger :: LeiosTestLedgerConfig
  , nodeConfigRandomness :: StdGen
  -- ^ The root of all the test's randomness; see 'Seeds'.
  , nodeConfigAnnouncementAgeLimits :: LeiosAnnouncementAgeLimits
  , nodeConfigLastShutDownWasClean :: Bool
  -- ^ If not, the ChainDB validates all it holds when it opens, as a node's
  -- does after a crash.
  , nodeConfigCsj :: CSJConfig
  }

defaultNodeUnderTestConfig :: SecurityParam -> LeiosTestLedgerConfig -> NodeUnderTestConfig
defaultNodeUnderTestConfig nodeConfigSecurityParam nodeConfigLedger =
  NodeUnderTestConfig
    { nodeConfigSecurityParam
    , nodeConfigLedger
    , nodeConfigRandomness = mkStdGen 0
    , nodeConfigAnnouncementAgeLimits = defaultLeiosAnnouncementAgeLimits
    , nodeConfigLastShutDownWasClean = True
    , nodeConfigCsj = CSJDisabled
    }

-- | All the randomness of a Leios node-vs-environment test.
data Seeds a = Seeds
  { seedBlockFetchSalt :: a
  , seedEnvPeerSharing :: a
  , seedGsmAntiThunderingHerd :: a
  , seedKeepAliveAndPeerSharing :: a
  , seedNodeToNodeApps :: a
  , seedSnapshotDelay :: a
  -- ^ The ChainDB needs a seed for its snapshot delay whatever its snapshot
  -- policy, so this one is real, like the rest, rather than a dummy that a test
  -- might come to depend on.
  }
  deriving (Functor, Foldable, Traversable)

-- | Every seed is split off the one generator, as a running node splits its own,
-- so no two share a stream.
splitSeeds :: StdGen -> Seeds StdGen
splitSeeds = evalState (mapM (\() -> state splitGen) (Seeds () () () () () ()))

configSeeds :: NodeUnderTestConfig -> Seeds StdGen
configSeeds = splitSeeds . nodeConfigRandomness

-- | The peer address these tests use: a peer is just a number.
newtype PeerAddr = PeerAddr Int
  deriving stock (Eq, Ord, Show)
  deriving newtype (Hashable, NFData, NoThunks)

-- | A running node, and the handles a test needs on it for its gray-box
-- predicates.
data NodeUnderTest m = NodeUnderTest
  { nodeChainDB :: ChainDB m Blk
  , nodeTopLevelConfig :: TopLevelConfig Blk
  , nodeKernel :: NodeKernel m PeerAddr (ConnectionId ()) Blk
  , nodeApps :: BlockNodeToNodeVersion Blk -> NodeApps m
  , nodeToClientApps :: NodeToClientApps m
  , nodeVersions :: NodeVersions m
  , nodeSeeds :: Seeds StdGen
  , nodeLeiosAcquisitions :: LeiosAcquisitions m
  -- ^ Where a test emits the endorser blocks and closures the node
  -- acquires, as the node's LeiosFetch would.
  , nodeNewLeiosValidClaims :: STM m (Map LeiosClaim LeiosAnnouncement)
  -- ^ The claim of each new Leios certification the node's ChainDB has
  -- validated since the node started, with the announcement it certifies
  , nodeConnectedPeers :: StrictTVar m (Set PeerAddr)
  -- ^ The peers the node has a connection to.
  }

-- | Add a chain to the node's ChainDB, oldest first, starting at genesis
addBlocks :: IOLike m => NodeUnderTest m -> [Blk] -> m ()
addBlocks node = addBlocksAfter node Origin

-- | Add a chain to the node's ChainDB, oldest first, given its first block's
-- predecessor
--
-- A 'LeiosTestBlock''s ledger view is the same at every slot.
addBlocksAfter :: IOLike m => NodeUnderTest m -> WithOrigin Blk -> [Blk] -> m ()
addBlocksAfter node predecessor blks =
  sequence_ $
    zipWith
      ( \prev blk ->
          ChainDB.addBlock_
            (nodeChainDB node)
            noPunishment
            (certRb prev blk)
            blk
      )
      (predecessor : map NotOrigin blks)
      blks
 where
  cfg = nodeTopLevelConfig node
  leiosView = SJust (ltlcLeios (configLedger cfg))
  certRb prev blk = case prev of
    Origin -> SNothing
    NotOrigin p ->
      certRbInfo
        (configBlock cfg)
        (getHeader blk)
        (NotOrigin (blockSlot p))
        leiosView
        (latestAnnouncement (getHeader p))

-- | The node's node-to-node applications, at every mini-protocol's bytes.
type NodeApps m =
  NTN.Apps
    m
    PeerAddr
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    NodeToNodeInitiatorResult
    ()

-- | The node's node-to-client applications, at every mini-protocol's typed
-- messages ('NTC.identityCodecs').
type NodeToClientApps m =
  NTC.Apps
    m
    (ConnectionId ())
    (AnyMessage (ChainSync (Serialised Blk) (Point Blk) (Tip Blk)))
    (AnyMessage (LocalTxSubmission (GenTx Blk) (ApplyTxErr Blk)))
    (Stateful.AnyMessage (LocalStateQuery Blk (Point Blk) (Query Blk)) LocalStateQuery.State)
    (AnyMessage (LocalTxMonitor (GenTxId Blk) (LocalTxMonitorTx Blk) SlotNo))
    ()

-- | The node's node-to-node applications for each version it supports, as it
-- offers them on a connection where it is both initiator and responder.
type NodeVersions m =
  Versions
    NodeToNodeVersion
    NodeToNodeVersionData
    ( OuroborosBundleWithExpandedCtx
        'Mux.InitiatorResponderMode
        PeerAddr
        PeerTrustable
        ByteString
        m
        NodeToNodeInitiatorResult
        ()
    )

-- | Run the node over the given mocked filesystems, then shut it down.
--
-- As in a node's database directory, the immutable file system holds the
-- ImmutableDB, and the volatile one holds every other database, each in its own
-- subdirectory. The ledger and GSM file systems go unused.
withNodeUnderTest ::
  NodeUnderTestConfig ->
  Tracers (IOSim s) (ConnectionId PeerAddr) (ConnectionId ()) Blk ->
  NodeDBs (StrictTMVar (IOSim s) MockFS) ->
  LeiosDbHandle (IOSim s) ->
  (NodeUnderTest (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeUnderTest = withNodeUnderTestObservingClaims ignoreNewLeiosValidClaim

-- The observer is part of the fixture's real ChainDB callback transaction,
-- after publication and the independent observation map. A retry therefore
-- rolls all three back; no production synchronization point is introduced.
withNodeUnderTestObservingClaims ::
  (LeiosClaim -> LeiosAnnouncement -> STM (IOSim s) ()) ->
  NodeUnderTestConfig ->
  Tracers (IOSim s) (ConnectionId PeerAddr) (ConnectionId ()) Blk ->
  NodeDBs (StrictTMVar (IOSim s) MockFS) ->
  LeiosDbHandle (IOSim s) ->
  (NodeUnderTest (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeUnderTestObservingClaims observe cfg tracers nodeDBs rawLeiosDB body = do
  let seeds = configSeeds cfg
  leiosTxCache <- newNodeLeiosTxCache (0, 1) -- Deterministic simulation fixture.
  let leiosDB = withCacheRetirement leiosTxCache rawLeiosDB
  -- What a node with Genesis disabled, the default, runs with, but for
  -- ChainSync jumping, which the test chooses.
  let genesisConfig = disableGenesisConfig{gcCSJConfig = nodeConfigCsj cfg}
  (genesisArgs, updateChainDbArgs) <- mkGenesisNodeKernelArgs genesisConfig
  hasBeenCaughtUp <- GSM.newHasBeenCaughtUp
  leiosAcquisitions <- newLeiosAcquisitions
  newLeiosValidClaims <- mkNewLeiosValidClaims
  validClaimsSinceStart <- newTVarIO Map.empty
  let onNewLeiosValidClaim claim ann = do
        modifyTVar validClaimsSinceStart (Map.insert claim ann)
        recordNewLeiosValidClaim newLeiosValidClaims claim ann
        observe claim ann
  -- The ChainDB and the node each get their own resource registry. The node's
  -- registry is nested inside the ChainDB's, and the body runs inside both. So
  -- on the way out, the body finishes first, then the node's threads stop, and
  -- only then does the ChainDB close.
  withRegistry $ \dbRegistry -> do
    bracket
      ( fst
          <$> openChainDB
            dbRegistry
            (topLevelConfigOf cfg)
            (leiosTestInitExtLedger (nodeConfigLedger cfg))
            (mountedIn (nodeDBsImm nodeDBs))
            (mountedIn (nodeDBsVol nodeDBs))
            (seedSnapshotDelay seeds)
            (fst (mkInMemoryArgs ()))
            leiosDB
            leiosAcquisitions
            onNewLeiosValidClaim
            ChainDB.defaultArgs
            ( (if nodeConfigLastShutDownWasClean cfg then id else ChainDB.ensureValidateAll)
                . updateChainDbArgs
                . delaySnapshotsOnceCaughtUp hasBeenCaughtUp
            )
      )
      ChainDB.closeDB
      $ \chainDB -> withRegistry $ \kernelRegistry -> do
        btime <- mkBlockchainTime cfg kernelRegistry chainDB
        publicPeerSelectionStateVar <- makePublicPeerSelectionStateVar
        kernelArgs <-
          nodeKernelArgsEnforceInvariants
            . (\args -> args{leiosAnnouncementAgeLimits = nodeConfigAnnouncementAgeLimits cfg})
            <$> mkNodeKernelArgs
              kernelRegistry
              (mkUnsafeSalt (fst (random (seedBlockFetchSalt seeds))))
              (seedGsmAntiThunderingHerd seeds)
              (seedKeepAliveAndPeerSharing seeds)
              (topLevelConfigOf cfg)
              mempty
              tracers
              btime
              nodeSystemTime
              InFutureCheck.defaultClockSkew
              -- With Genesis disabled, there is no historicity cutoff.
              (\_getGsmState -> HistoricityCheck.noCheck)
              chainDB
              leiosDB
              leiosTxCache
              leiosAcquisitions
              (consumeNewLeiosValidClaims newLeiosValidClaims)
              -- How long the node stays caught up at least, which does not
              -- matter, since it never leaves.
              0
              -- Without ChainSync jumping, the node starts caught up, as one
              -- that was caught up when it last shut down does, and never judges
              -- its selection too old, so it stays caught up however far the
              -- simulated clock runs ahead of the test's chain.
              --
              -- ChainSync jumping ignores a peer that connects while the node is
              -- caught up, so with it, the node instead starts syncing. It stays
              -- so, since nothing tells it that it has the peers it needs to
              -- leave.
              Nothing
              GSM.MarkerFileView
                { GSM.touchMarkerFile = pure ()
                , GSM.removeMarkerFile = pure ()
                , GSM.hasMarkerFile = pure $ case nodeConfigCsj cfg of
                    CSJDisabled -> True
                    CSJEnabled{} -> False
                }
              hasBeenCaughtUp
              (pure DontUseBootstrapPeers)
              publicPeerSelectionStateVar
              genesisArgs
              DiffusionPipeliningOn
              Nothing
              TxSubmissionLogicV1
              OneSlotBefore
              NoTxSubmissionInitDelay
        kernel <- initNodeKernel kernelArgs
        peerMetrics <- newPeerMetric Diffusion.peerMetricsConfiguration
        let apps =
              mkNodeToNodeApps
                (seedNodeToNodeApps seeds)
                NTN.nullTracers
                defaultChainSyncIdleTimeout
                genesisConfig
                kernelArgs
                kernel
                peerMetrics
                (const encodePeerAddr)
                (const decodePeerAddr)
        connectedPeers <- newTVarIO Set.empty
        withLeiosFetchWorkers (getLeiosFetchKernel kernel) $
          body
            NodeUnderTest
              { nodeChainDB = chainDB
              , nodeTopLevelConfig = topLevelConfigOf cfg
              , nodeKernel = kernel
              , nodeApps = apps
              , nodeToClientApps =
                  NTC.mkApps kernel NTC.nullTracers NTC.identityCodecs (NTC.mkHandlers kernelArgs kernel)
              , nodeVersions =
                  mkNodeToNodeInitiatorResponderVersions
                    (featureFlags kernelArgs)
                    (miniProtocolParameters kernelArgs)
                    nodeVersionData
                    (supportedNodeToNodeVersions (Proxy @Blk))
                    apps
              , nodeSeeds = seeds
              , nodeLeiosAcquisitions = leiosAcquisitions
              , nodeNewLeiosValidClaims = readTVar validClaimsSinceStart
              , nodeConnectedPeers = connectedPeers
              }

-- | A node whose ledger view forecasts further ahead than any test runs.
withNode :: (NodeUnderTest (IOSim s) -> IOSim s a) -> IOSim s a
withNode = withNodeForecastingOnly 100000

-- | 'withNode', with ChainSync jumping, of this many slots at a time.
withJumpingNode :: SlotNo -> (NodeUnderTest (IOSim s) -> IOSim s a) -> IOSim s a
withJumpingNode jumpSize body = do
  nodeDBs <- emptyNodeDBs
  leiosDB <- newLeiosDBInMemory
  withNodeUnderTest
    (forecastingOnly testCommittee testQuorumStakeThreshold 100000)
      { nodeConfigCsj = CSJEnabled CSJEnabledConfig{csjcJumpSize = jumpSize}
      }
    nullTracers
    nodeDBs
    leiosDB
    body

-- | A node whose ledger view forecasts this many slots past its immutable tip.
withNodeForecastingOnly :: SlotNo -> (NodeUnderTest (IOSim s) -> IOSim s a) -> IOSim s a
withNodeForecastingOnly range body = do
  nodeDBs <- emptyNodeDBs
  leiosDB <- newLeiosDBInMemory
  withNodeUnderTest
    (forecastingOnly testCommittee testQuorumStakeThreshold range)
    nullTracers
    nodeDBs
    leiosDB
    body

-- | 'withNode', but with these tracers.
withNodeTracers ::
  Tracers (IOSim s) (ConnectionId PeerAddr) (ConnectionId ()) Blk ->
  (NodeUnderTest (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeTracers tracers body = do
  nodeDBs <- emptyNodeDBs
  leiosDB <- newLeiosDBInMemory
  withNodeUnderTest
    (forecastingOnly testCommittee testQuorumStakeThreshold 100000)
    tracers
    nodeDBs
    leiosDB
    body

-- | 'withNode', observing each actual new-claim publication transaction.
-- The observer must not consume the stream used by the node's focuser.
withNodeObservingClaims ::
  (LeiosClaim -> LeiosAnnouncement -> STM (IOSim s) ()) ->
  (NodeUnderTest (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeObservingClaims observe body = do
  leiosDB <- newLeiosDBInMemory
  withNodeOverObservingClaims leiosDB observe body

-- | 'withNodeOver' with the same transaction observer as 'withNodeObservingClaims'.
withNodeOverObservingClaims ::
  LeiosDbHandle (IOSim s) ->
  (LeiosClaim -> LeiosAnnouncement -> STM (IOSim s) ()) ->
  (NodeUnderTest (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeOverObservingClaims leiosDB observe body = do
  nodeDBs <- emptyNodeDBs
  withNodeUnderTestObservingClaims
    observe
    (forecastingOnly testCommittee testQuorumStakeThreshold 100000)
    nullTracers
    nodeDBs
    leiosDB
    body

-- | 'withNode', but with these announcement age limits.
withNodeAgeLimits ::
  LeiosAnnouncementAgeLimits -> (NodeUnderTest (IOSim s) -> IOSim s a) -> IOSim s a
withNodeAgeLimits limits body = do
  nodeDBs <- emptyNodeDBs
  leiosDB <- newLeiosDBInMemory
  withNodeUnderTest
    (forecastingOnly testCommittee testQuorumStakeThreshold 100000)
      { nodeConfigAnnouncementAgeLimits = limits
      }
    nullTracers
    nodeDBs
    leiosDB
    body

-- | 'withNodeForecastingOnly', but with this committee in the node's ledger
-- view, and the largest quorum stake threshold.
withNodeCommittee ::
  LeiosCommittee -> SlotNo -> (NodeUnderTest (IOSim s) -> IOSim s a) -> IOSim s a
withNodeCommittee committee range body = do
  nodeDBs <- emptyNodeDBs
  leiosDB <- newLeiosDBInMemory
  withNodeUnderTest (forecastingOnly committee maxBound range) nullTracers nodeDBs leiosDB body

-- | 'withNode' over the given LeiosDB, which a test can fill before the node
-- starts.
withNodeOver :: LeiosDbHandle (IOSim s) -> (NodeUnderTest (IOSim s) -> IOSim s a) -> IOSim s a
withNodeOver leiosDB body = do
  nodeDBs <- emptyNodeDBs
  withNodeOverDBs nodeDBs leiosDB body

-- | 'withNode' over the given databases, which a test can fill before the node
-- starts, or reuse to restart it.
withNodeOverDBs ::
  NodeDBs (StrictTMVar (IOSim s) MockFS) ->
  LeiosDbHandle (IOSim s) ->
  (NodeUnderTest (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeOverDBs =
  withNodeUnderTest
    (forecastingOnly testCommittee testQuorumStakeThreshold 100000)
    nullTracers

-- | 'withNodeOverDBs', after a crash of the node that last used the databases.
withNodeOverDBsAfterUncleanShutdown ::
  NodeDBs (StrictTMVar (IOSim s) MockFS) ->
  LeiosDbHandle (IOSim s) ->
  (NodeUnderTest (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeOverDBsAfterUncleanShutdown =
  withNodeUnderTest
    (forecastingOnly testCommittee testQuorumStakeThreshold 100000)
      { nodeConfigLastShutDownWasClean = False
      }
    nullTracers

-- | The configuration of a node whose ledger view has this committee and quorum
-- stake threshold and forecasts this many slots past its immutable tip.
forecastingOnly :: LeiosCommittee -> UnitInterval -> SlotNo -> NodeUnderTestConfig
forecastingOnly committee quorumStakeThreshold range =
  defaultNodeUnderTestConfig
    k
    LeiosTestLedgerConfig
      { ltlcHardForkParams =
          HardFork.defaultEraParams k (slotLengthFromSec 1) HardFork.NoPerasEnabled
      , ltlcForecastRange = range
      , ltlcLeios =
          MkLeiosLedgerView
            { llvCommittee = committee
            , llvQuorumStakeThreshold = quorumStakeThreshold
            , llvAnnouncementPeriod = Milliseconds32 1000
            , llvVotePeriod = Milliseconds32 4000
            , llvDiffusionPeriod = Milliseconds32 1000
            , llvMaxEbBodySize = maxEbBodySize
            , llvMaxTxSize = maxBound
            , llvMaxEbTxsSize = maxEbBodySize
            }
      }
 where
  k = SecurityParam $ knownNonZeroBounded @10

-- | The largest endorser block, and total size of the transactions it
-- references, that the node's ledger admits.
maxEbBodySize :: BytesSize
maxEbBodySize = 5000

-- | The version data a relay offers: it accepts inbound connections and shares
-- peers.
nodeVersionData :: NodeToNodeVersion -> NodeToNodeVersionData
nodeVersionData version =
  stdVersionDataNTN
    (getNetworkMagic LeiosTestBlockConfig)
    InitiatorAndResponderDiffusionMode
    PeerSharingEnabled
    (getLocalPerasSupport mempty version)

encodePeerAddr :: PeerAddr -> CBOR.Encoding
encodePeerAddr (PeerAddr n) = encode n

decodePeerAddr :: CBOR.Decoder s PeerAddr
decodePeerAddr = PeerAddr <$> decode

-- | The node's slot clock, derived from the ledger as a real node's is.
mkBlockchainTime ::
  NodeUnderTestConfig ->
  ResourceRegistry (IOSim s) ->
  ChainDB (IOSim s) Blk ->
  IOSim s (BlockchainTime (IOSim s))
mkBlockchainTime cfg registry chainDB =
  hardForkBlockchainTime
    HardForkBlockchainTimeArgs
      { hfbtBackoffDelay = pure (BackoffDelay 1)
      , hfbtGetLedgerState = ledgerState <$> ChainDB.getCurrentLedger chainDB
      , hfbtLedgerConfig = configLedger (topLevelConfigOf cfg)
      , hfbtRegistry = registry
      , hfbtSystemTime = nodeSystemTime
      , hfbtTracer = nullTracer
      , hfbtMaxClockRewind = 0
      }

topLevelConfigOf :: NodeUnderTestConfig -> TopLevelConfig Blk
topLevelConfigOf NodeUnderTestConfig{nodeConfigSecurityParam, nodeConfigLedger} =
  singleNodeLeiosTestConfig nodeConfigLedger nodeConfigSecurityParam

-- | A node's database directory, mounting each database in its own
-- subdirectory as 'stdMkChainDbHasFS' does, but on a mock file system.
mountedIn :: StrictTMVar (IOSim s) MockFS -> ChainDB.RelativeMountPoint -> SomeHasFS (IOSim s)
mountedIn mockFS (ChainDB.RelativeMountPoint path) =
  SomeHasFS $ subdirectoryHasFS (mkFsPath [path]) (simHasFS mockFS)

-- | The wall-clock onset of the slot on 'nodeSystemTime': slots last a second.
slotOnset :: SlotNo -> RelativeTime
slotOnset = RelativeTime . fromIntegral . unSlotNo

-- | The node's wall clock, from its block's system start, as a running node's.
nodeSystemTime :: SystemTime (IOSim s)
nodeSystemTime = defaultSystemTime (getSystemStart LeiosTestBlockConfig) nullTracer
