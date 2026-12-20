{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

-- | Run the whole Node
--
-- Intended for qualified import.
module Ouroboros.Consensus.Node
  ( run
  , runWith
  , mkNodeToNodeApps
  , mkNodeToNodeInitiatorVersions
  , mkNodeToNodeInitiatorResponderVersions

    -- * Standard arguments
  , StdRunNodeArgs (..)
  , stdBfcSaltIO
  , stdLowLevelRunNodeArgsIO
  , stdMkChainDbHasFS
  , stdRunDataDiffusion
  , stdVersionDataNTC
  , stdVersionDataNTN
  , stdWithCheckedDB

    -- * Exposed by 'run' et al
  , ChainDB.RelativeMountPoint (..)
  , ChainDB.TraceEvent (..)
  , ChainDbArgs (..)
  , HardForkBlockchainTimeArgs (..)
  , LastShutDownWasClean (..)
  , LowLevelRunNodeArgs (..)
  , MempoolCapacityBytesOverride (..)
  , NodeDatabasePaths (..)
  , immutableDbPath
  , nonImmutableDbPath
  , NodeKernel (..)
  , NodeKernelArgs (..)
  , PreparationLeadSlots (..)
  , ProtocolInfo (..)
  , RunNode
  , RunNodeArgs (..)
  , TxSubmissionLogic (..)
  , SnapshotPolicyArgs (..)
  , Tracers
  , Tracers' (..)
  , pattern DoDiskSnapshotChecksum
  , pattern NoDoDiskSnapshotChecksum
  , ChainSyncIdleTimeout (..)

    -- * Internal helpers
  , delaySnapshotsOnceCaughtUp
  , mkNodeKernelArgs
  , nodeKernelArgsEnforceInvariants
  , openChainDB
  ) where

import Cardano.Base.FeatureFlags (CardanoFeatureFlag)
import Cardano.Configuration (TxSubmissionLogic (..), txSubmissionLogicParameters)
import Cardano.Crypto.Seed (readSeedFromSystemEntropy, runMonadRandomWithSeed)
import Cardano.Crypto.Util (getRandomWord64)
import qualified Cardano.Network.Diffusion as Cardano.Diffusion
import Cardano.Network.Diffusion.Configuration (ChainSyncIdleTimeout (..))
import qualified Cardano.Network.Diffusion.Configuration as Diffusion
import qualified Cardano.Network.Diffusion.Policies as Cardano.Diffusion
import qualified Cardano.Network.LedgerPeerConsensusInterface as Cardano
import Cardano.Network.NodeToClient
  ( ConnectionId
  , LocalAddress
  , NodeToClientVersionData (..)
  , combineVersions
  , simpleSingletonVersions
  )
import Cardano.Network.NodeToNode
  ( DiffusionMode (..)
  , ExceptionInHandler (..)
  , MiniProtocolParameters (..)
  , NodeToNodeVersionData (..)
  , RemoteAddress
  , mkDefaultMiniProtocolParameters
  )
import Cardano.Network.NodeToNode.Version (getLocalPerasSupport)
import Cardano.Network.PeerSelection (ChurnMode (ChurnMode), PeerTrustable, UseBootstrapPeers (..))
import Cardano.Network.Protocol.ChainSync.Codec.TimeLimits (timeLimitsChainSync)
import qualified Codec.CBOR.Decoding as CBOR
import qualified Codec.CBOR.Encoding as CBOR
import Codec.Serialise (DeserialiseFailure)
import qualified Control.Concurrent.Class.MonadSTM.Strict as StrictSTM
import Control.DeepSeq (NFData)
import Control.Monad (forM_, when)
import Control.Monad.Class.MonadTime.SI (MonadTime)
import Control.Monad.Class.MonadTimer.SI (MonadTimer)
import Control.ResourceRegistry
import Control.Tracer (Tracer, contramap, traceWith)
import Data.ByteString.Lazy (ByteString)
import Data.Functor (void)
import Data.Functor.Contravariant (Predicate (..))
import Data.Hashable (Hashable)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import Data.Time (NominalDiffTime)
import Data.Typeable (Typeable)
import Data.Void (Void)
import Data.Word (Word64)
import qualified Network.Mux as Mux
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime hiding (getSystemStart)
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Config.SupportsNode
import Ouroboros.Consensus.Ledger.Abstract (ValuesMK)
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerState (..))
import Ouroboros.Consensus.Leios.Acquisitions (LeiosAcquisitions (..), newLeiosAcquisitions)
import Ouroboros.Consensus.Leios.AdaptiveEndorsements (LeiosAdaptiveEbConfig)
import Ouroboros.Consensus.Leios.Cert (LeiosClaim)
import Ouroboros.Consensus.Leios.NewValidClaims (NewLeiosValidClaims (..), mkNewLeiosValidClaims)
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement)
import qualified Ouroboros.Consensus.Mempool as Mempool
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client.HistoricityCheck
  ( HistoricityCheck
  )
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client.HistoricityCheck as HistoricityCheck
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client.InFutureCheck as InFutureCheck
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
  ( LeiosFetchStaticEnv
  , defaultLeiosFetchStaticEnv
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel (withLeiosFetchWorkers)
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( LeiosAnnouncementAgeLimits
  , defaultLeiosAnnouncementAgeLimits
  )
import qualified Ouroboros.Consensus.Network.NodeToClient as NTC
import qualified Ouroboros.Consensus.Network.NodeToNode as NTN
import Ouroboros.Consensus.Node.DbLock
import Ouroboros.Consensus.Node.DbMarker
import Ouroboros.Consensus.Node.ExitPolicy
import Ouroboros.Consensus.Node.GSM (GsmNodeKernelArgs (..))
import qualified Ouroboros.Consensus.Node.GSM as GSM
import Ouroboros.Consensus.Node.Genesis
  ( GenesisConfig (..)
  , GenesisNodeKernelArgs (..)
  , mkGenesisNodeKernelArgs
  )
import Ouroboros.Consensus.Node.InitStorage
import Ouroboros.Consensus.Node.NetworkProtocolVersion
import Ouroboros.Consensus.Node.ProtocolInfo
import Ouroboros.Consensus.Node.Recovery
import Ouroboros.Consensus.Node.RethrowPolicy
import Ouroboros.Consensus.Node.Run
import Ouroboros.Consensus.Node.Tracers
import Ouroboros.Consensus.NodeKernel
import Ouroboros.Consensus.Storage.ChainDB
  ( ChainDB
  , ChainDbArgs
  , TraceEvent
  )
import qualified Ouroboros.Consensus.Storage.ChainDB as ChainDB
import qualified Ouroboros.Consensus.Storage.ChainDB.Impl.Args as ChainDB
import Ouroboros.Consensus.Storage.LedgerDB.Args
import Ouroboros.Consensus.Storage.LedgerDB.Snapshots
import Ouroboros.Consensus.Storage.LeiosDB (LeiosDbHandle, withLeiosDBSQLite)
import Ouroboros.Consensus.Storage.LeiosDB.Cache (withCacheRetirement)
import Ouroboros.Consensus.Util.Args
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.Orphans ()
import Ouroboros.Consensus.Util.Time (secondsToNominalDiffTime)
import Ouroboros.Network.BlockFetch
  ( BlockFetchConfiguration (..)
  , PraosFetchMode (..)
  )
import qualified Ouroboros.Network.Diffusion as Diffusion
import qualified Ouroboros.Network.Diffusion.Policies as Diffusion
import Ouroboros.Network.Magic
import Ouroboros.Network.Mux (OuroborosBundleWithExpandedCtx)
import Ouroboros.Network.PeerSelection.Governor.Types
  ( PublicPeerSelectionState
  )
import Ouroboros.Network.PeerSelection.LedgerPeers
  ( LedgerPeersConsensusInterface (..)
  , RawBlockHash (..)
  )
import Ouroboros.Network.PeerSelection.PeerMetric
  ( PeerMetrics
  , newPeerMetric
  , reportMetric
  )
import Ouroboros.Network.PeerSelection.PeerSharing (PeerSharing)
import Ouroboros.Network.PeerSelection.PeerSharing.Codec
  ( decodeRemoteAddress
  , encodeRemoteAddress
  )
import Ouroboros.Network.PerasSupport (PerasSupport (..))
import Ouroboros.Network.Protocol.Handshake.Version (Versions)
import Ouroboros.Network.RethrowPolicy
import Ouroboros.Network.TxSubmission.Inbound.V2.Types (TxSubmissionInitDelay)
import qualified SafeWildCards
import System.Exit (ExitCode (..))
import System.FS.API (SomeHasFS (..))
import System.FS.API.Types (MountPoint (..))
import System.FS.IO (ioHasFS)
import System.FilePath ((</>))
import System.Random (StdGen, newStdGen, splitGen)

{-------------------------------------------------------------------------------
  The arguments to the Consensus Layer node functionality
-------------------------------------------------------------------------------}

-- How to add a new argument
--
-- 1) As a Consensus Layer maintainer, use your judgement to determine whether
-- the new argument belongs in 'RunNodeArgs' or 'LowLevelArgs'. Give it the type
-- that seems most " natural ", future-proof, and useful for the whole range of
-- invocations: our tests, our own benchmarks, deployment on @mainnet@, etc. The
-- major litmus test is: it only belongs in 'RunNodeArgs' if /every/ invocation
-- of our node code must specify it.
--
-- 2) If you add it to 'LowLevelArgs', you'll have type errors in
-- 'stdLowLevelRunNodeArgsIO'. To fix them, you'll need to either hard-code a
-- default value or else extend 'StdRunNodeArgs' with a new sufficient field.
--
-- 3) When extending either 'RunNodeArgs' or 'StdRunNodeArgs', the
-- @cardano-node@ will have to be updated, so consider the Node Team's
-- preferences when choosing the new field's type. As an oversimplification,
-- Consensus /owns/ 'RunNodeArgs' while Node /owns/ 'StdRunNodeArgs', but it's
-- always worth spending some effort to try to find a type that satisfies both
-- teams.

-- | Arguments expected from any invocation of 'runWith', whether by deployed
-- code, tests, etc.
type RunNodeArgs ::
  (Type -> Type) ->
  Type ->
  Type ->
  Type ->
  Type
data RunNodeArgs m addrNTN addrNTC blk = RunNodeArgs
  { rnTraceConsensus :: Tracers m (ConnectionId addrNTN) (ConnectionId addrNTC) blk
  -- ^ Consensus tracers
  , rnTraceNTN :: NTN.Tracers m addrNTN blk DeserialiseFailure
  -- ^ Protocol tracers for node-to-node communication
  , rnTraceNTC :: NTC.Tracers m (ConnectionId addrNTC) blk DeserialiseFailure
  -- ^ Protocol tracers for node-to-client communication
  , rnProtocolInfo :: ProtocolInfo blk
  -- ^ Protocol info
  , rnNodeKernelHook ::
      ResourceRegistry m ->
      NodeKernel m addrNTN (ConnectionId addrNTC) blk ->
      m ()
  -- ^ Hook called after the initialisation of the 'NodeKernel'
  --
  -- Called on the 'NodeKernel' after creating it, but before the network
  -- layer is initialised.
  , rnPeerSharing :: PeerSharing
  -- ^ Network PeerSharing miniprotocol willingness flag
  , rnGetUseBootstrapPeers :: STM m UseBootstrapPeers
  , rnGenesisConfig :: GenesisConfig
  , rnFeatureFlags :: Set CardanoFeatureFlag
  -- ^ Enabled experimental features
  , rnMempoolTimeoutConfig :: Maybe Mempool.MempoolTimeoutConfig
  , rnPreparedForgingLeadSlots :: PreparationLeadSlots
  -- ^ How many slots ahead the node looks for a slot it leads, to prepare the
  -- block.
  --
  -- Should the node select another chain meanwhile, it forges on that chain
  -- without what it prepared, so preparing early never forges on a stale tip.
  -- Transactions arriving after preparing are not in the block.
  --
  -- A block forged without preparation certifies and announces no endorser
  -- block, so 'NoPreparation' turns off Leios in the blocks the node forges.
  , rnTxSubmissionLogic :: TxSubmissionLogic
  -- ^ The tx-submission logic to run, as @cardano-config@ parses it:
  -- 'TxSubmissionLogicV1', or 'TxSubmissionLogicV2' with its
  -- @NodeTxSubmissionConfig@, the tx-submission window and request size. Only
  -- the V2 logic reads those, on connections from @NodeToNodeV_16@.
  --
  -- 'TxSubmissionLogic' will eventually be upstreamed from @cardano-config@
  -- to @ouroboros-network@.
  --
  -- See the networking specs' section on tx-submission
  -- https://ouroboros-network.cardano.intersectmbo.org/pdfs/network-spec/network-spec.pdf.
  , rnTxSubmissionInitDelay :: TxSubmissionInitDelay
  }

-- | Arguments that usually only tests /directly/ specify.
--
-- A non-testing invocation probably wouldn't explicitly provide these values to
-- 'runWith'. The @cardano-node@, for example, instead calls the 'run'
-- abbreviation, which uses 'stdLowLevelRunNodeArgsIO' to indirectly specify
-- these low-level values from the higher-level 'StdRunNodeArgs'.
type LowLevelRunNodeArgs ::
  (Type -> Type) ->
  Type ->
  Type ->
  Type ->
  Type
data LowLevelRunNodeArgs m addrNTN addrNTC blk
  = LowLevelRunNodeArgs
  { llrnWithCheckedDB ::
      forall a.
      ( LastShutDownWasClean ->
        (ChainDB m blk -> m a -> m a) ->
        m a
      ) ->
      m a
  -- ^ An action that will receive a marker indicating whether the previous
  -- shutdown was considered clean and a wrapper for installing a handler to
  -- create a clean file on exit if needed. See
  -- 'Ouroboros.Consensus.Node.Recovery.runWithCheckedDB'.
  , llrnChainDbArgsDefaults :: Incomplete ChainDbArgs m blk
  -- ^ The " static " ChainDB arguments
  , llrnMkImmutableHasFS :: ChainDB.RelativeMountPoint -> SomeHasFS m
  -- ^ File-system on which the directory for the ImmutableDB will
  -- be created.
  , llrnMkVolatileHasFS :: ChainDB.RelativeMountPoint -> SomeHasFS m
  -- ^ File-system on which the directories for databases other than the ImmutableDB will
  -- be created.
  , llrnWithLeiosDB :: forall a. (LeiosDbHandle m -> m a) -> m a
  -- ^ Open the LeiosDB, run the action with it, and close it.
  , llrnCustomiseChainDbArgs ::
      Complete ChainDbArgs m blk ->
      Complete ChainDbArgs m blk
  -- ^ Customise the 'ChainDbArgs'. 'StdRunNodeArgs' will use this field to
  -- set various options that are exposed in @cardano-node@ configuration
  -- files.
  , llrnCustomiseNodeKernelArgs ::
      NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk ->
      NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk
  -- ^ Customise the 'NodeArgs'
  , llrnBfcSalt :: Diffusion.Salt
  -- ^ Ie 'bfcSalt'
  , llrnRng :: StdGen
  -- ^ StdGen for various applications, e.g. keep-alive, chain-sync, gsm anti
  -- thundering herd
  , llrnLeiosTxCacheSalt :: (Word64, Word64)
  -- ^ Secret 128-bit salt for the Leios transaction cache. Generate it
  -- independently of 'llrnRng'; 'stdLowLevelRunNodeArgsIO' reads OS entropy.
  -- Simulations may supply a deterministic salt.
  , llrnCustomiseHardForkBlockchainTimeArgs ::
      HardForkBlockchainTimeArgs m blk ->
      HardForkBlockchainTimeArgs m blk
  -- ^ Customise the 'HardForkBlockchainTimeArgs'
  , llrnChainSyncIdleTimeout :: ChainSyncIdleTimeout
  -- ^ custom Chain-Sync idle timeout
  , llrnGenesisConfig :: GenesisConfig
  , llrnRunDataDiffusion ::
      NodeKernel m addrNTN (ConnectionId addrNTC) blk ->
      Cardano.Diffusion.CardanoConsensusArguments addrNTN m ->
      Cardano.Diffusion.Applications
        addrNTN
        NodeToNodeVersion
        NodeToNodeVersionData
        addrNTC
        NodeToClientVersion
        NodeToClientVersionData
        PeerTrustable
        m
        NodeToNodeInitiatorResult ->
      m ()
  -- ^ How to run the data diffusion applications
  --
  -- 'run' will not return before this does.
  , llrnVersionDataNTC :: NodeToClientVersionData
  , llrnVersionDataNTN :: NodeToNodeVersion -> NodeToNodeVersionData
  , llrnNodeToNodeVersions :: Map NodeToNodeVersion (BlockNodeToNodeVersion blk)
  -- ^ node-to-node protocol versions to run.
  , llrnNodeToClientVersions :: Map NodeToClientVersion (BlockNodeToClientVersion blk)
  -- ^ node-to-client protocol versions to run.
  , llrnMaxCaughtUpAge :: NominalDiffTime
  -- ^ If the volatile tip is older than this, then the node will exit the
  -- @CaughtUp@ state.
  , llrnMaxClockSkew :: InFutureCheck.ClockSkew
  -- ^ Maximum clock skew
  , llrnPublicPeerSelectionStateVar :: StrictSTM.StrictTVar m (PublicPeerSelectionState addrNTN)
  , llrnLdbFlavorArgs :: LedgerDbBackendArgs m blk
  -- ^ The flavor arguments
  , llrnFeatureFlags :: Set CardanoFeatureFlag
  -- ^ Enabled experimental features
  }

data NodeDatabasePaths
  = -- | Databases will be stored under this path, such that given a
    -- path @/foo@, databases will be in @/foo/{immutable,volatile,...}@.
    OnePathForAllDbs
      FilePath
  | MultipleDbPaths
      -- | Immutable path, usually pointing to a non-necessarily
      -- performant volume. ImmutableDB will be stored under this path,
      -- so given @/foo@, the ImmutableDB will be in @/foo/immutable@.
      FilePath
      -- | Non-immutable (volatile data) path, usually pointing to a
      -- performant volume. Databases other than the ImmutableDB will
      -- be stored under this path, so given @/bar@, it will contain
      -- @/bar/{volatile,ledger,...}@.
      FilePath

immutableDbPath :: NodeDatabasePaths -> FilePath
immutableDbPath (OnePathForAllDbs f) = f
immutableDbPath (MultipleDbPaths imm _) = imm

nonImmutableDbPath :: NodeDatabasePaths -> FilePath
nonImmutableDbPath (OnePathForAllDbs f) = f
nonImmutableDbPath (MultipleDbPaths _ vol) = vol

-- | Higher-level arguments that can determine the 'LowLevelRunNodeArgs' under
-- some usual assumptions for realistic use cases such as in @cardano-node@.
--
-- See 'stdLowLevelRunNodeArgsIO'.
data StdRunNodeArgs m blk
  = StdRunNodeArgs
  { srnBfcMaxConcurrencyBulkSync :: Maybe Word
  , srnBfcMaxConcurrencyDeadline :: Maybe Word
  , srnChainDbValidateOverride :: Bool
  -- ^ If @True@, validate the ChainDB on init no matter what
  , srnDatabasePath :: NodeDatabasePaths
  -- ^ Location of the DBs
  , srnDiffusionArguments :: Cardano.Diffusion.CardanoNodeArguments m
  , srnDiffusionConfiguration :: Cardano.Diffusion.CardanoConfiguration m
  , srnDiffusionTracers :: Cardano.Diffusion.CardanoTracers m
  , srnEnableInDevelopmentVersions :: Bool
  -- ^ If @False@, then the node will limit the negotiated NTN and NTC
  -- versions to the latest " official " release (as chosen by Network and
  -- Consensus Team, with input from Node Team)
  , srnTraceChainDB :: Tracer m (ChainDB.TraceEvent blk)
  , srnMaybeMempoolCapacityOverride :: Maybe MempoolCapacityBytesOverride
  -- ^ Determine whether to use the system default mempool capacity or explicitly set
  -- capacity of the mempool.
  , srnChainSyncIdleTimeout :: ChainSyncIdleTimeout
  , srnLeiosAdaptiveEb :: Maybe LeiosAdaptiveEbConfig
  -- ^ Scale the endorser blocks this node forges down after announcements
  -- miss their quorum; 'Nothing' forges them at the capacity the protocol
  -- allows.
  , srnLeiosFetchConfig :: Maybe LeiosFetchStaticEnv
  -- ^ Ordinary fetch tuning; Nothing uses consensus defaults.
  , srnLeiosAnnouncementAgeLimits :: Maybe LeiosAnnouncementAgeLimits
  -- ^ Overrides 'defaultLeiosAnnouncementAgeLimits', how old an announcement
  -- the node relays or accepts. A network whose immutable tip is only minutes
  -- old, such as a test network, has to set its own, smaller limits.
  , -- Ad hoc values to replace default ChainDB configurations
    srnSnapshotPolicyArgs :: SnapshotPolicyArgs
  , srnQueryBatchSize :: QueryBatchSize
  , srnLedgerDbBackendArgs :: (StdGen -> (LedgerDbBackendArgs m blk, StdGen))
  -- ^ The 'StdGen' will be used to initialize the salt for the LSM backend. It
  -- is expected that it is the same 'StdGen' that is passed elsewhere in
  -- Consensus, i.e. 'llrnRng'.
  }

{-------------------------------------------------------------------------------
  Entrypoints to the Consensus Layer node functionality
-------------------------------------------------------------------------------}

pure []

-- | Combination of 'runWith' and 'stdLowLevelRunArgsIO'
run ::
  forall blk.
  RunNode blk =>
  RunNodeArgs IO RemoteAddress LocalAddress blk ->
  StdRunNodeArgs IO blk ->
  IO ()
run args stdArgs =
  stdLowLevelRunNodeArgsIO args stdArgs
    >>= runWith args encodeRemoteAddress decodeRemoteAddress

-- | Extra constraints used by `ouroboros-network`.
type NetworkIO m =
  ( MonadTime m
  , MonadTimer m
  , MonadLabelledSTM m
  )

-- | Extra constraints used by `ouroboros-network`.
type NetworkAddr addr =
  ( Ord addr
  , Typeable addr
  , NoThunks addr
  , NFData addr
  )

-- | Start a node.
--
-- This opens the 'ChainDB', sets up the 'NodeKernel' and initialises the
-- network layer.
--
-- This function runs forever unless an exception is thrown.
--
-- This function spawns a resource registry (which we will refer to as
-- __the consensus registry__) that will include the ChainDB as one of
-- its resources. When the Consensus layer is shut down, the consensus
-- resource registry will exit the scope of the 'withRegistry'
-- function. This causes all resources allocated in the registry
-- —including the ChainDB— to be closed.
--
-- During it's operation, different consensus threads will create
-- resources associated with the ChainDB, eg Forkers in the LedgerDB,
-- or Followers in the ChainDB. These resources are not created by the
-- database themselves (LedgerDB, VolatileDB, and ImmutableDB). For
-- example, chain selection opens a forker using the LedgerDB.
-- Crucially, this means that clients creating these resources are
-- instantiated after the ChainDB.
--
-- We rely on a specific sequence of events for this design to be correct:
--
-- - The ChainDB is only closed by exiting the scope of the consensus
--   resource registry.
--
-- - If a client creates resources tied to any of the
--   aforementioned databases and is forked into a separate thread,
--   that thread is linked to the consensus registry. Because resources
--   in a registry are deallocated in reverse order of allocation, any
--   resources created by such threads will be deallocated before the
--   ChainDB is closed, ensuring proper cleanup.
--
-- See also "Resource management in the LedgerDB" in
-- "Ouroboros.Consensus.Storage.LedgerDB.API" for a note on how resources are
-- tracked in the LedgerDB.
runWith ::
  forall m addrNTN addrNTC blk.
  ( RunNode blk
  , IOLike m
  , Hashable addrNTN -- the constraint comes from `initNodeKernel`
  , NetworkIO m
  , NetworkAddr addrNTN
  , Show addrNTN
  ) =>
  RunNodeArgs m addrNTN addrNTC blk ->
  (NodeToNodeVersion -> addrNTN -> CBOR.Encoding) ->
  (NodeToNodeVersion -> forall s. CBOR.Decoder s addrNTN) ->
  LowLevelRunNodeArgs m addrNTN addrNTC blk ->
  m ()
runWith RunNodeArgs{..} encAddrNtN decAddrNtN LowLevelRunNodeArgs{..} =
  llrnWithCheckedDB $ \(LastShutDownWasClean lastShutDownWasClean) continueWithCleanChainDB ->
    -- Opened outside the registry, so that it outlives every thread that reads
    -- it. The ChainDB and the NodeKernel share it.
    --
    -- TODO Once the ledger reads the closures of certified endorser blocks:
    -- the ChainDB's replay must resolve them, ChainSel must not select a block
    -- certifying an endorser block whose closure the node lacks, and copying
    -- such a block to the ImmutableDB must wait until that closure is in the
    -- LeiosDB's immutable partition, so that the non-immutable database
    -- directory can be deleted between restarts.
    llrnWithLeiosDB $ \leiosDB -> withRegistry $ \registry ->
      handleJust
        -- Ignore exception thrown in connection handlers and diffusion.
        -- Also ignore 'ExitSuccess'.
        ( runPredicate $
            Predicate
              ( \err ->
                  case fromException @ExceptionInLinkedThread err of
                    Just (ExceptionInLinkedThread _ err') ->
                      (/= Just ExitSuccess) $ fromException err'
                    Nothing -> False
              )
              <> Predicate (isNothing . fromException @ExceptionInHandler)
              <> Predicate (isNothing . fromException @Diffusion.Failure)
        )
        ( \err ->
            traceWith (consensusErrorTracer rnTraceConsensus) err
              >> throwIO err
        )
        $ do
          let systemStart :: SystemStart
              systemStart = getSystemStart (configBlock cfg)

              systemTime :: SystemTime m
              systemTime =
                defaultSystemTime
                  systemStart
                  (blockchainTimeTracer rnTraceConsensus)

          (genesisArgs, setLoEinChainDbArgs) <-
            mkGenesisNodeKernelArgs llrnGenesisConfig
          hasBeenCaughtUp <- GSM.newHasBeenCaughtUp

          let maybeValidateAll
                | lastShutDownWasClean =
                    id
                | otherwise =
                    -- When the last shutdown was not clean, validate the complete
                    -- ChainDB to detect and recover from any disk corruption.
                    ChainDB.ensureValidateAll

          forM_ (sanityCheckConfig cfg) $ \issue ->
            traceWith (consensusSanityCheckTracer rnTraceConsensus) issue
          let snapshotPolicyArgs =
                lgrSnapshotPolicyArgs $ ChainDB.cdbLgrDbArgs llrnChainDbArgsDefaults
          forM_ (sanityCheckSnapshotPolicyArgs (configSecurityParam cfg) snapshotPolicyArgs) $ \issue ->
            traceWith (consensusSanityCheckTracer rnTraceConsensus) issue

          -- Where the node emits what it acquires, to the ChainDB among
          -- others.
          leiosTxCache <- newNodeLeiosTxCache llrnLeiosTxCacheSalt
          let cacheGuardedLeiosDB = withCacheRetirement leiosTxCache leiosDB
          leiosAcquisitions <- newLeiosAcquisitions
          -- Where the ChainDB passes the claim of each new Leios certification
          -- it validates, for the node kernel, its only consumer. Create it
          -- before opening ChainDB so startup publications remain pending.
          -- See @docs/fetch-policy/leiosfetch-improved.md#verified-certificate-notifications@.
          newLeiosValidClaims <- mkNewLeiosValidClaims
          (chainDB, finalArgs) <-
            openChainDB
              registry
              cfg
              initLedger
              llrnMkImmutableHasFS
              llrnMkVolatileHasFS
              snapshotDelayRng
              llrnLdbFlavorArgs
              cacheGuardedLeiosDB
              leiosAcquisitions
              (recordNewLeiosValidClaim newLeiosValidClaims)
              llrnChainDbArgsDefaults
              ( setLoEinChainDbArgs
                  . delaySnapshotsOnceCaughtUp hasBeenCaughtUp
                  . maybeValidateAll
                  . llrnCustomiseChainDbArgs
              )

          continueWithCleanChainDB chainDB $ do
            btime <-
              hardForkBlockchainTime $
                llrnCustomiseHardForkBlockchainTimeArgs $
                  HardForkBlockchainTimeArgs
                    { hfbtBackoffDelay = pure $ BackoffDelay 60
                    , hfbtGetLedgerState =
                        ledgerState <$> ChainDB.getCurrentLedger chainDB
                    , hfbtLedgerConfig = configLedger cfg
                    , hfbtRegistry = registry
                    , hfbtSystemTime = systemTime
                    , hfbtTracer =
                        contramap
                          (fmap (fromRelativeTime systemStart))
                          (blockchainTimeTracer rnTraceConsensus)
                    , hfbtMaxClockRewind = secondsToNominalDiffTime 20
                    }

            nodeKernelArgs <- do
              durationUntilTooOld <-
                GSM.realDurationUntilTooOld
                  (configLedger cfg)
                  (ledgerState <$> ChainDB.getCurrentLedger chainDB)
                  llrnMaxCaughtUpAge
                  systemTime
              let gsmMarkerFileView =
                    case ChainDB.cdbsHasFSGsmDB $ ChainDB.cdbsArgs finalArgs of
                      SomeHasFS x -> GSM.realMarkerFileView chainDB x
                  historicityCheck getGsmState =
                    case gcHistoricityCutoff llrnGenesisConfig of
                      Nothing -> HistoricityCheck.noCheck
                      Just historicityCutoff ->
                        HistoricityCheck.mkCheck systemTime getGsmState historicityCutoff
              fmap (nodeKernelArgsEnforceInvariants . llrnCustomiseNodeKernelArgs) $
                mkNodeKernelArgs
                  registry
                  llrnBfcSalt
                  gsmAntiThunderingHerd
                  keepAliveRng
                  cfg
                  llrnFeatureFlags
                  rnTraceConsensus
                  btime
                  systemTime
                  llrnMaxClockSkew
                  historicityCheck
                  chainDB
                  cacheGuardedLeiosDB
                  leiosTxCache
                  leiosAcquisitions
                  (consumeNewLeiosValidClaims newLeiosValidClaims)
                  llrnMaxCaughtUpAge
                  (Just durationUntilTooOld)
                  gsmMarkerFileView
                  hasBeenCaughtUp
                  rnGetUseBootstrapPeers
                  llrnPublicPeerSelectionStateVar
                  genesisArgs
                  DiffusionPipeliningOn
                  rnMempoolTimeoutConfig
                  rnTxSubmissionLogic
                  rnPreparedForgingLeadSlots
                  rnTxSubmissionInitDelay
            nodeKernel <- initNodeKernel nodeKernelArgs
            withLeiosFetchWorkers (getLeiosFetchKernel nodeKernel) $ do
              rnNodeKernelHook registry nodeKernel
              churnModeVar <- StrictSTM.newTVarIO (ChurnMode (Cardano.PraosFetchMode FetchModeDeadline))
              churnMetrics <- newPeerMetric Diffusion.peerMetricsConfiguration
              let consensusDiffusionArgs =
                    Cardano.Diffusion.CardanoConsensusArguments
                      { Cardano.Diffusion.churnModeVar
                      , Cardano.Diffusion.churnMetrics
                      , Cardano.Diffusion.ledgerPeersAPI =
                          LedgerPeersConsensusInterface
                            { lpGetLatestSlot = getImmTipSlot nodeKernel
                            , lpGetLedgerPeers = fromMaybe [] <$> getPeersFromCurrentLedger nodeKernel (const True)
                            , lpExtraAPI =
                                Cardano.LedgerPeersConsensusInterface
                                  { Cardano.readFetchMode = getFetchMode nodeKernel
                                  , Cardano.getLedgerStateJudgement = GSM.gsmStateToLedgerJudgement <$> getGsmState nodeKernel
                                  , Cardano.updateOutboundConnectionsState =
                                      let varOcs = getOutboundConnectionsState nodeKernel
                                       in \newOcs -> do
                                            oldOcs <- readTVar varOcs
                                            when (newOcs /= oldOcs) $ writeTVar varOcs newOcs
                                  , Cardano.getImmutableBlockPoint = \targetBlock k -> do
                                      case targetBlock of
                                        GenesisPoint -> k (pure (Left Cardano.ImmutableBlockPointGenesisPoint))
                                        (BlockPoint targetSlot (RawBlockHash targetHash)) ->
                                          case fromShortRawHash (Proxy @blk) targetHash of
                                            -- TODO: eventually we want to return
                                            -- a proper error value here, see
                                            -- https://github.com/IntersectMBO/ouroboros-network/issues/5396
                                            Nothing -> error "RawBlockHash size does not match the expected size for the HeaderHash of the block type"
                                            Just targetHeaderHash -> do
                                              let targetPoint = RealPoint targetSlot targetHeaderHash
                                              ChainDB.waitForImmutableBlock (getChainDB nodeKernel) targetPoint >>= \case
                                                Left ChainDB.TipIsOrigin -> k (pure (Left Cardano.ImmutableBlockPointTipIsOrigin))
                                                Left ChainDB.TargetNewerThanTip -> k (pure (Left Cardano.ImmutableBlockPointNotYetImmutable))
                                                Right (RealPoint actualSlot actualHash) ->
                                                  k (pure . Right $ BlockPoint actualSlot (RawBlockHash $ toShortRawHash (Proxy @blk) actualHash))
                                  }
                            }
                      , Cardano.Diffusion.readUseBootstrapPeers = rnGetUseBootstrapPeers
                      , Cardano.Diffusion.freshBytes = getFreshBytes nodeKernel
                      , Cardano.Diffusion.freshMaxBytes = getFreshMaxBytes nodeKernel
                      }

              stdGen <- StrictSTM.newTVarIO peerSelectionRng
              let ntnApps =
                    mkNodeToNodeApps
                      ntnAppsRng
                      rnTraceNTN
                      llrnChainSyncIdleTimeout
                      llrnGenesisConfig
                      nodeKernelArgs
                      nodeKernel
                      churnMetrics
                      encAddrNtN
                      decAddrNtN
                  ntcApps = mkNodeToClientApps nodeKernelArgs nodeKernel
                  apps =
                    mkDiffusionApplications
                      stdGen
                      consensusDiffusionArgs
                      (miniProtocolParameters nodeKernelArgs)
                      ntnApps
                      ntcApps
                      nodeKernel

              llrnRunDataDiffusion nodeKernel consensusDiffusionArgs apps
 where
  (gsmAntiThunderingHerd, rng') = splitGen llrnRng
  (peerSelectionRng, rng'') = splitGen rng'
  (keepAliveRng, rng''') = splitGen rng''
  (ntnAppsRng, snapshotDelayRng) = splitGen rng'''

  ProtocolInfo
    { pInfoConfig = cfg
    , pInfoInitLedger = initLedger
    } = rnProtocolInfo

  codecConfig :: CodecConfig blk
  !codecConfig = configCodec cfg

  mkNodeToClientApps ::
    NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk ->
    NodeKernel m addrNTN (ConnectionId addrNTC) blk ->
    BlockNodeToClientVersion blk ->
    NodeToClientVersion ->
    NTC.Apps m (ConnectionId addrNTC) ByteString ByteString ByteString ByteString ()
  mkNodeToClientApps nodeKernelArgs nodeKernel blockVersion networkVersion =
    NTC.mkApps
      nodeKernel
      rnTraceNTC
      (NTC.defaultCodecs codecConfig blockVersion networkVersion)
      (NTC.mkHandlers nodeKernelArgs nodeKernel)

  mkDiffusionApplications ::
    StrictSTM.StrictTVar m StdGen ->
    Cardano.Diffusion.CardanoConsensusArguments addrNTN m ->
    MiniProtocolParameters ->
    ( BlockNodeToNodeVersion blk ->
      NodeToNodeApps m addrNTN
    ) ->
    ( BlockNodeToClientVersion blk ->
      NodeToClientVersion ->
      NTC.Apps
        m
        (ConnectionId addrNTC)
        ByteString
        ByteString
        ByteString
        ByteString
        ()
    ) ->
    NodeKernel m addrNTN (ConnectionId addrNTC) blk ->
    Cardano.Diffusion.Applications
      addrNTN
      NodeToNodeVersion
      NodeToNodeVersionData
      addrNTC
      NodeToClientVersion
      NodeToClientVersionData
      PeerTrustable
      m
      NodeToNodeInitiatorResult
  mkDiffusionApplications
    stdGenVar
    consensusDiffusionArgs
    miniProtocolParams
    ntnApps
    ntcApps
    kernel =
      apps
     where
      apps =
        Diffusion.Applications
          { Diffusion.daApplicationInitiatorMode =
              mkNodeToNodeInitiatorVersions
                llrnFeatureFlags
                miniProtocolParams
                llrnVersionDataNTN
                llrnNodeToNodeVersions
                ntnApps
          , Diffusion.daApplicationInitiatorResponderMode =
              mkNodeToNodeInitiatorResponderVersions
                llrnFeatureFlags
                miniProtocolParams
                llrnVersionDataNTN
                llrnNodeToNodeVersions
                ntnApps
          , Diffusion.daLocalResponderApplication =
              combineVersions
                [ simpleSingletonVersions
                    version
                    llrnVersionDataNTC
                    (\versionData -> NTC.responder version versionData $ ntcApps blockVersion version)
                | (version, blockVersion) <- Map.toList llrnNodeToClientVersions
                ]
          , Diffusion.daRethrowPolicy = consensusRethrowPolicy (Proxy @blk)
          , Diffusion.daReturnPolicy = returnPolicy
          , Diffusion.daRepromoteErrorDelay = Diffusion.repromoteErrorDelay
          , Diffusion.daLocalRethrowPolicy = localRethrowPolicy
          , daPeerSelectionPolicy =
              Cardano.Diffusion.simpleChurnModePeerSelectionPolicy
                stdGenVar
                (StrictSTM.readTVar $ Cardano.Diffusion.churnModeVar consensusDiffusionArgs)
                (Cardano.Diffusion.churnMetrics consensusDiffusionArgs)
          , Diffusion.daPeerSharingRegistry = getPeerSharingRegistry kernel
          }

      localRethrowPolicy :: RethrowPolicy
      localRethrowPolicy = mempty

  runPredicate :: Predicate a -> a -> Maybe a
  runPredicate (Predicate p) err = if p err then Just err else Nothing

-- | The node-to-node applications, exchanging bytes.
type NodeToNodeApps m addrNTN =
  NTN.Apps
    m
    addrNTN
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

-- | The node's node-to-node applications, for a connection of the given
-- version.
mkNodeToNodeApps ::
  forall m addrNTN addrNTC blk.
  ( RunNode blk
  , IOLike m
  , MonadTime m
  , MonadTimer m
  , Ord addrNTN
  , Hashable addrNTN
  , Show addrNTN
  ) =>
  StdGen ->
  NTN.Tracers m addrNTN blk DeserialiseFailure ->
  ChainSyncIdleTimeout ->
  GenesisConfig ->
  NodeKernelArgs m addrNTN addrNTC blk ->
  NodeKernel m addrNTN addrNTC blk ->
  PeerMetrics m addrNTN ->
  (NodeToNodeVersion -> addrNTN -> CBOR.Encoding) ->
  (NodeToNodeVersion -> forall s. CBOR.Decoder s addrNTN) ->
  BlockNodeToNodeVersion blk ->
  NodeToNodeApps m addrNTN
mkNodeToNodeApps
  ntnAppsRng
  traceNTN
  chainSyncIdleTimeout
  genesisConfig
  nodeKernelArgs
  nodeKernel
  peerMetrics
  encAddrNTN
  decAddrNTN
  version =
    NTN.mkApps
      nodeKernel
      ntnAppsRng
      traceNTN
      (NTN.defaultCodecs (configCodec (getTopLevelConfig nodeKernel)) version encAddrNTN decAddrNTN)
      NTN.byteLimits
      (timeLimitsChainSync chainSyncIdleTimeout)
      (gcChainSyncLoPBucketConfig genesisConfig)
      (gcCSJConfig genesisConfig)
      (reportMetric Diffusion.peerMetricsConfiguration peerMetrics)
      (NTN.mkHandlers nodeKernelArgs nodeKernel)

-- | The node's node-to-node applications for each version it supports, on
-- connections where it is only the initiator.
mkNodeToNodeInitiatorVersions ::
  Set CardanoFeatureFlag ->
  MiniProtocolParameters ->
  (NodeToNodeVersion -> NodeToNodeVersionData) ->
  Map NodeToNodeVersion blockVersion ->
  ( blockVersion ->
    NodeToNodeApps m addrNTN
  ) ->
  Versions
    NodeToNodeVersion
    NodeToNodeVersionData
    ( OuroborosBundleWithExpandedCtx
        'Mux.InitiatorMode
        addrNTN
        PeerTrustable
        ByteString
        m
        NodeToNodeInitiatorResult
        Void
    )
mkNodeToNodeInitiatorVersions featureFlags miniProtocolParams versionDataNTN nodeToNodeVersions ntnApps =
  combineVersions
    [ simpleSingletonVersions
        version
        (versionDataNTN version)
        ( \versionData ->
            NTN.initiator featureFlags miniProtocolParams version versionData
            -- Initiator side won't start responder side of Peer
            -- Sharing protocol so we give a dummy implementation
            -- here.
            $
              ntnApps blockVersion
        )
    | (version, blockVersion) <- Map.toList nodeToNodeVersions
    ]

-- | The node's node-to-node applications for each version it supports, on
-- connections where it is both initiator and responder.
mkNodeToNodeInitiatorResponderVersions ::
  Set CardanoFeatureFlag ->
  MiniProtocolParameters ->
  (NodeToNodeVersion -> NodeToNodeVersionData) ->
  Map NodeToNodeVersion blockVersion ->
  ( blockVersion ->
    NodeToNodeApps m addrNTN
  ) ->
  Versions
    NodeToNodeVersion
    NodeToNodeVersionData
    ( OuroborosBundleWithExpandedCtx
        'Mux.InitiatorResponderMode
        addrNTN
        PeerTrustable
        ByteString
        m
        NodeToNodeInitiatorResult
        ()
    )
mkNodeToNodeInitiatorResponderVersions featureFlags miniProtocolParams versionDataNTN nodeToNodeVersions ntnApps =
  combineVersions
    [ simpleSingletonVersions
        version
        (versionDataNTN version)
        ( \versionData ->
            NTN.initiatorAndResponder featureFlags miniProtocolParams version versionData $
              ntnApps blockVersion
        )
    | (version, blockVersion) <- Map.toList nodeToNodeVersions
    ]

-- | Check the DB marker, lock the DB and look for the clean shutdown marker.
--
-- Run the body action with the DB locked.
stdWithCheckedDB ::
  forall blk a.
  (StandardHash blk, Typeable blk) =>
  Proxy blk ->
  Tracer IO (TraceEvent blk) ->
  FilePath ->
  NetworkMagic ->
  -- | Body action with last shutdown was clean.
  (LastShutDownWasClean -> (ChainDB IO blk -> IO a -> IO a) -> IO a) ->
  IO a
stdWithCheckedDB pb tracer databasePath networkMagic body = do
  -- Check the DB marker first, before doing the lock file, since if the
  -- marker is not present, it expects an empty DB dir.
  either throwIO return
    =<< checkDbMarker
      hasFS
      mountPoint
      networkMagic

  -- Then create the lock file.
  withLockDB mountPoint $ runWithCheckedDB pb tracer hasFS body
 where
  mountPoint = MountPoint databasePath
  hasFS = ioHasFS mountPoint

openChainDB ::
  forall m blk.
  (RunNode blk, IOLike m) =>
  ResourceRegistry m ->
  TopLevelConfig blk ->
  -- | Initial ledger
  ExtLedgerState blk ValuesMK ->
  -- | Immutable FS, see 'NodeDatabasePaths'
  (ChainDB.RelativeMountPoint -> SomeHasFS m) ->
  -- | Volatile FS, see 'NodeDatabasePaths'
  (ChainDB.RelativeMountPoint -> SomeHasFS m) ->
  -- | RNG used to randomise snapshot delays
  StdGen ->
  LedgerDbBackendArgs m blk ->
  -- | The node's LeiosDB
  LeiosDbHandle m ->
  -- | The node's Leios acquisitions
  LeiosAcquisitions m ->
  -- | Where the ChainDB passes the claim of each new Leios certification it
  -- validates
  (LeiosClaim -> LeiosAnnouncement -> STM m ()) ->
  -- | A set of default arguments (possibly modified from 'defaultArgs')
  Incomplete ChainDbArgs m blk ->
  -- | Customise the 'ChainDbArgs'
  (Complete ChainDbArgs m blk -> Complete ChainDbArgs m blk) ->
  m (ChainDB m blk, Complete ChainDbArgs m blk)
openChainDB registry cfg initLedger fsImm fsVol delayRng flavorArgs leiosDB leiosAcquisitions onNewLeiosValidClaim defArgs customiseArgs =
  let args =
        customiseArgs $
          ChainDB.completeChainDbArgs
            registry
            cfg
            initLedger
            (nodeImmutableDbChunkInfo (configStorage cfg))
            (nodeCheckIntegrity (configStorage cfg))
            fsImm
            fsVol
            delayRng
            flavorArgs
            leiosDB
            (subscribeLeiosAcquisitions leiosAcquisitions)
            onNewLeiosValidClaim
            defArgs
   in (,args) <$> ChainDB.openDB args

-- | Write requested ledger snapshots right away until the node has been caught
-- up, and only wait out the randomised delay from then on, see
-- 'ChainDB.cdbsDelaySnapshots'.
--
-- The delay spreads the writes of the nodes at the tip over time, which does
-- not matter while syncing. It does cost memory then: the ledger state being
-- snapshotted stays alive for the whole delay, and the current ledger state
-- moves so far from it in that time that the two share little.
--
-- Once caught up, the node keeps delaying even if it falls behind again, for
-- example because it lost its peers or was eclipsed.
delaySnapshotsOnceCaughtUp ::
  IOLike m =>
  GSM.HasBeenCaughtUp m ->
  ChainDbArgs f m blk ->
  ChainDbArgs f m blk
delaySnapshotsOnceCaughtUp hasBeenCaughtUp args =
  args
    { ChainDB.cdbsArgs =
        (ChainDB.cdbsArgs args)
          { ChainDB.cdbsDelaySnapshots =
              atomically $ GSM.awaitHasBeenCaughtUp hasBeenCaughtUp
          }
    }

mkNodeKernelArgs ::
  forall m addrNTN addrNTC blk.
  (RunNode blk, IOLike m) =>
  ResourceRegistry m ->
  Diffusion.Salt ->
  StdGen ->
  StdGen ->
  TopLevelConfig blk ->
  Set CardanoFeatureFlag ->
  Tracers m (ConnectionId addrNTN) (ConnectionId addrNTC) blk ->
  BlockchainTime m ->
  SystemTime m ->
  InFutureCheck.ClockSkew ->
  (m GSM.GsmState -> HistoricityCheck m blk) ->
  ChainDB m blk ->
  LeiosDbHandle m ->
  NodeLeiosTxCache m ->
  LeiosAcquisitions m ->
  STM m (NonEmpty (LeiosClaim, LeiosAnnouncement)) ->
  NominalDiffTime ->
  Maybe (GSM.WrapDurationUntilTooOld m blk) ->
  GSM.MarkerFileView m ->
  -- | The one given to 'delaySnapshotsOnceCaughtUp' for the ChainDB
  GSM.HasBeenCaughtUp m ->
  STM m UseBootstrapPeers ->
  StrictSTM.StrictTVar m (PublicPeerSelectionState addrNTN) ->
  GenesisNodeKernelArgs m blk ->
  DiffusionPipeliningSupport ->
  Maybe Mempool.MempoolTimeoutConfig ->
  TxSubmissionLogic ->
  PreparationLeadSlots ->
  TxSubmissionInitDelay ->
  m (NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk)
mkNodeKernelArgs
  registry
  bfcSalt
  gsmAntiThunderingHerd
  rng
  cfg
  featureFlags
  tracers
  btime
  systemTime
  maxClockSkew
  chainSyncHistoricityCheck
  chainDB
  leiosDB
  leiosTxCache
  leiosAcquisitions
  nextNewLeiosValidClaims
  maxCaughtUpAge
  gsmDurationUntilTooOld
  gsmMarkerFileView
  gsmHasBeenCaughtUp
  getUseBootstrapPeers
  publicPeerSelectionStateVar
  genesisArgs
  getDiffusionPipeliningSupport
  mempoolTimeoutConfig
  txSubmissionLogic
  preparedForgingLeadSlots
  txSubmissionInitDelay =
    do
      let (kaRng, rng') = splitGen rng
          (psRng, rng'') = splitGen rng'
          (lfRng, ttRng) = splitGen rng''
          miniProtocolParameters =
            uncurry mkDefaultMiniProtocolParameters $
              txSubmissionLogicParameters txSubmissionLogic
      return
        NodeKernelArgs
          { tracers
          , registry
          , cfg
          , featureFlags
          , btime
          , systemTime
          , chainDB
          , leiosDB
          , leiosTxCache
          , initChainDB = nodeInitChainDB
          , chainSyncFutureCheck =
              InFutureCheck.realHeaderInFutureCheck maxClockSkew systemTime
          , maxClockSkew
          , chainSyncHistoricityCheck
          , blockFetchSize = estimateBlockSize
          , mempoolCapacityOverride = NoMempoolCapacityBytesOverride
          , mempoolTimeoutConfig = mempoolTimeoutConfig
          , preparedForgingLeadSlots
          , leiosAdaptiveEb = Nothing
          , miniProtocolParameters
          , blockFetchConfiguration =
              Diffusion.mkDefaultBlockFetchConfiguration miniProtocolParameters bfcSalt
          , gsmArgs =
              GsmNodeKernelArgs
                { gsmAntiThunderingHerd
                , gsmDurationUntilTooOld
                , gsmMarkerFileView
                , gsmMinCaughtUpDuration = maxCaughtUpAge
                , gsmHasBeenCaughtUp
                }
          , getUseBootstrapPeers
          , keepAliveRng = kaRng
          , peerSharingRng = psRng
          , txTierRng = ttRng
          , leiosAcquisitions
          , nextNewLeiosValidClaims
          , leiosFetchRng = lfRng
          , leiosFetchConfig = defaultLeiosFetchStaticEnv
          , leiosAnnouncementAgeLimits = defaultLeiosAnnouncementAgeLimits
          , publicPeerSelectionStateVar
          , genesisArgs
          , getDiffusionPipeliningSupport
          , txSubmissionInitDelay
          }

-- | We allow the user running the node to customise the 'NodeKernelArgs'
-- through 'llrnCustomiseNodeKernelArgs', but there are some limits to some
-- values. This function makes sure we don't exceed those limits and that the
-- values are consistent.
nodeKernelArgsEnforceInvariants ::
  NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk ->
  NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk
nodeKernelArgsEnforceInvariants nodeKernelArgs =
  nodeKernelArgs
    { miniProtocolParameters =
        miniProtocolParameters
          { -- If 'blockFetchPipeliningMax' exceeds the configured default, it
            -- would be a protocol violation.
            blockFetchPipeliningMax =
              min
                (blockFetchPipeliningMax miniProtocolParameters)
                (blockFetchPipeliningMax defaultParameters)
          }
    , blockFetchConfiguration =
        blockFetchConfiguration
          { -- 'bfcMaxRequestsInflight' must be <= 'blockFetchPipeliningMax'
            bfcMaxRequestsInflight =
              min
                (bfcMaxRequestsInflight blockFetchConfiguration)
                (fromIntegral $ blockFetchPipeliningMax miniProtocolParameters)
          }
    }
 where
  NodeKernelArgs{..} = nodeKernelArgs
  defaultParameters =
    mkDefaultMiniProtocolParameters
      (txSubmissionLogicVersion miniProtocolParameters)
      (nodeTxSubmissionConfig miniProtocolParameters)

{-------------------------------------------------------------------------------
  Arguments for use in the real node
-------------------------------------------------------------------------------}

-- | How to locate the ChainDB on disk
stdMkChainDbHasFS ::
  FilePath ->
  ChainDB.RelativeMountPoint ->
  SomeHasFS IO
stdMkChainDbHasFS rootPath (ChainDB.RelativeMountPoint relPath) =
  SomeHasFS $ ioHasFS $ MountPoint $ rootPath </> relPath

stdBfcSaltIO :: IO Diffusion.Salt
stdBfcSaltIO = Diffusion.mkSaltIO

stdVersionDataNTN ::
  NetworkMagic ->
  DiffusionMode ->
  PeerSharing ->
  PerasSupport ->
  NodeToNodeVersionData
stdVersionDataNTN networkMagic diffusionMode peerSharing perasSupport =
  NodeToNodeVersionData
    { networkMagic
    , diffusionMode
    , peerSharing
    , query = False
    , perasSupport
    }

stdVersionDataNTC :: NetworkMagic -> NodeToClientVersionData
stdVersionDataNTC networkMagic =
  NodeToClientVersionData
    { networkMagic
    , query = False
    }

stdRunDataDiffusion ::
  NFData a =>
  Cardano.Diffusion.CardanoNodeArguments IO ->
  Cardano.Diffusion.CardanoConsensusArguments RemoteAddress IO ->
  Cardano.Diffusion.CardanoTracers IO ->
  Cardano.Diffusion.CardanoConfiguration IO ->
  Cardano.Diffusion.CardanoApplications IO a ->
  IO ()
stdRunDataDiffusion = \nodeArgs consensusArgs tracers config apps ->
  void $ Cardano.Diffusion.run nodeArgs consensusArgs tracers config apps

-- | Conveniently packaged 'LowLevelRunNodeArgs' arguments from a standard
-- non-testing invocation.
stdLowLevelRunNodeArgsIO ::
  forall blk.
  RunNode blk =>
  RunNodeArgs IO RemoteAddress LocalAddress blk ->
  StdRunNodeArgs IO blk ->
  IO
    ( LowLevelRunNodeArgs
        IO
        RemoteAddress
        LocalAddress
        blk
    )
stdLowLevelRunNodeArgsIO
  RunNodeArgs
    { rnProtocolInfo
    , rnPeerSharing
    , rnGenesisConfig
    , rnFeatureFlags
    , rnTraceConsensus
    }
  $(SafeWildCards.fields 'StdRunNodeArgs) = do
    llrnBfcSalt <- stdBfcSaltIO
    -- This salt protects against peer-chosen hash-table keys. Read fresh OS
    -- entropy rather than deriving it from the StdGen used for peer-visible
    -- protocols such as keep-alive. Entropy acquisition failure aborts startup.
    cacheSeed <- readSeedFromSystemEntropy 16
    let llrnLeiosTxCacheSalt =
          runMonadRandomWithSeed cacheSeed ((,) <$> getRandomWord64 <*> getRandomWord64)
    (ldbBackendArgs, llrnRng) <- srnLedgerDbBackendArgs <$> newStdGen
    pure
      LowLevelRunNodeArgs
        { llrnBfcSalt
        , llrnLeiosTxCacheSalt
        , llrnChainSyncIdleTimeout = srnChainSyncIdleTimeout
        , llrnGenesisConfig = rnGenesisConfig
        , llrnCustomiseHardForkBlockchainTimeArgs = id
        , llrnRng
        , llrnMkImmutableHasFS = stdMkChainDbHasFS $ immutableDbPath srnDatabasePath
        , llrnMkVolatileHasFS = stdMkChainDbHasFS $ nonImmutableDbPath srnDatabasePath
        , -- Beside the VolatileDB and the ImmutableDB, as 'NodeDatabasePaths'
          -- places them.
          llrnWithLeiosDB =
            withLeiosDBSQLite
              (leiosDbTracer rnTraceConsensus)
              (nonImmutableDbPath srnDatabasePath </> "leios.vol.db")
              (immutableDbPath srnDatabasePath </> "leios.imm.db")
        , llrnChainDbArgsDefaults = updateChainDbDefaults ChainDB.defaultArgs
        , llrnCustomiseChainDbArgs = id
        , llrnCustomiseNodeKernelArgs
        , llrnRunDataDiffusion =
            \_kernel cardanoConsensusDiffusionArgs apps ->
              stdRunDataDiffusion
                srnDiffusionArguments
                cardanoConsensusDiffusionArgs
                srnDiffusionTracers
                srnDiffusionConfiguration
                apps
        , llrnVersionDataNTC =
            stdVersionDataNTC networkMagic
        , llrnVersionDataNTN = \version ->
            stdVersionDataNTN
              networkMagic
              (Diffusion.dcMode srnDiffusionConfiguration)
              rnPeerSharing
              (getLocalPerasSupport rnFeatureFlags version)
        , llrnNodeToNodeVersions =
            limitToLatestReleasedVersion
              fst
              (supportedNodeToNodeVersions (Proxy @blk))
        , llrnNodeToClientVersions =
            limitToLatestReleasedVersion
              snd
              (supportedNodeToClientVersions (Proxy @blk))
        , llrnWithCheckedDB =
            -- 'stdWithCheckedDB' uses the FS just to check for the clean file.
            -- We put that one in the immutable path.
            stdWithCheckedDB (Proxy @blk) srnTraceChainDB (immutableDbPath srnDatabasePath) networkMagic
        , llrnMaxCaughtUpAge = secondsToNominalDiffTime $ 20 * 60 -- 20 min
        , llrnMaxClockSkew =
            InFutureCheck.defaultClockSkew
        , llrnPublicPeerSelectionStateVar =
            Diffusion.dcPublicPeerSelectionVar srnDiffusionConfiguration
        , llrnLdbFlavorArgs = ldbBackendArgs
        , llrnFeatureFlags = rnFeatureFlags
        }
   where
    networkMagic :: NetworkMagic
    networkMagic = getNetworkMagic $ configBlock $ pInfoConfig rnProtocolInfo

    updateChainDbDefaults ::
      Incomplete ChainDbArgs IO blk ->
      Incomplete ChainDbArgs IO blk
    updateChainDbDefaults =
      ChainDB.updateSnapshotPolicyArgs srnSnapshotPolicyArgs
        . ChainDB.updateQueryBatchSize srnQueryBatchSize
        . ChainDB.updateTracer srnTraceChainDB
        . ( if not srnChainDbValidateOverride
              then id
              else ChainDB.ensureValidateAll
          )

    llrnCustomiseNodeKernelArgs ::
      NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk ->
      NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk
    llrnCustomiseNodeKernelArgs =
      overBlockFetchConfiguration modifyBlockFetchConfiguration
        . modifyMempoolCapacityOverride
        . modifyLeiosAnnouncementAgeLimits
        . maybe id (\config nka -> nka{leiosFetchConfig = config}) srnLeiosFetchConfig
     where
      modifyBlockFetchConfiguration =
        maybe
          id
          (\mc bfc -> bfc{bfcMaxConcurrencyDeadline = mc})
          srnBfcMaxConcurrencyDeadline
          . maybe
            id
            (\mc bfc -> bfc{bfcMaxConcurrencyBulkSync = mc})
            srnBfcMaxConcurrencyBulkSync
      modifyMempoolCapacityOverride =
        maybe
          id
          (\mc nka -> nka{mempoolCapacityOverride = mc})
          srnMaybeMempoolCapacityOverride
      modifyLeiosAnnouncementAgeLimits =
        maybe
          id
          (\limits nka -> nka{leiosAnnouncementAgeLimits = limits})
          srnLeiosAnnouncementAgeLimits
          . (\nka -> nka{leiosAdaptiveEb = srnLeiosAdaptiveEb})

    -- Limit the node version unless srnEnableInDevelopmentVersions is set
    limitToLatestReleasedVersion ::
      forall k v.
      Ord k =>
      ((Maybe NodeToNodeVersion, Maybe NodeToClientVersion) -> Maybe k) ->
      Map k v ->
      Map k v
    limitToLatestReleasedVersion prj =
      if srnEnableInDevelopmentVersions
        then id
        else case prj $ latestReleasedNodeVersion (Proxy @blk) of
          Nothing -> id
          Just version -> Map.takeWhileAntitone (<= version)

{-------------------------------------------------------------------------------
  Miscellany
-------------------------------------------------------------------------------}

overBlockFetchConfiguration ::
  (BlockFetchConfiguration -> BlockFetchConfiguration) ->
  NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk ->
  NodeKernelArgs m addrNTN (ConnectionId addrNTC) blk
overBlockFetchConfiguration f args =
  args
    { blockFetchConfiguration = f blockFetchConfiguration
    }
 where
  NodeKernelArgs{blockFetchConfiguration} = args
