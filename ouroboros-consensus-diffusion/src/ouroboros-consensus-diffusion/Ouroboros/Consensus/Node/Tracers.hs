{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

module Ouroboros.Consensus.Node.Tracers
  ( -- * All tracers of a node bundled together
    Tracers
  , Tracers' (..)
  , nullTracers
  , showTracers

    -- * Specific tracers
  , TraceForgeEvent (..)
  , TraceLabelCreds (..)
  , TracePerasCertInclusionEvent (..)
  , TracePerasVoteForgingEvent (..)
  ) where

import Control.Exception (SomeException)
import Control.Tracer (Tracer, nullTracer, (>$<))
import Data.Text (Text)
import Data.Time (UTCTime)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime
import Ouroboros.Consensus.Forecast (OutsideForecastRange)
import Ouroboros.Consensus.Genesis.Governor (TraceGDDEvent)
import Ouroboros.Consensus.Ledger.Extended (ExtValidationError)
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Ledger.SupportsProtocol
import Ouroboros.Consensus.Leios.Protocol (NotCertifiable)
import Ouroboros.Consensus.Leios.Types (EndorserBlock, EndorserBlockHash, LeiosPoint)
import Ouroboros.Consensus.Leios.VoteState (TraceLeiosVoteState)
import Ouroboros.Consensus.Leios.Voting (TraceLeiosVoting)
import Ouroboros.Consensus.Mempool (TraceEventMempool, TransactionsToForge)
import Ouroboros.Consensus.MiniProtocol.BlockFetch.Server
  ( TraceBlockFetchServerEvent
  )
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client
  ( TraceChainSyncClientEvent
  )
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client.Jumping as CSJumping
import Ouroboros.Consensus.MiniProtocol.ChainSync.Server
  ( TraceChainSyncServerEvent
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
  ( TraceLeiosFetchClientEvent
  , TraceLeiosFetchServerEvent
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Trace (TraceLeiosNotifyClientEvent)
import Ouroboros.Consensus.MiniProtocol.LocalTxSubmission.Server
  ( TraceLocalTxSubmissionServerEvent (..)
  )
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.PerasCert
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.PerasVote
import Ouroboros.Consensus.Node.GSM (TraceGsmEvent)
import Ouroboros.Consensus.Peras.Cert.Inclusion.Trace
  ( TracePerasCertInclusionEvent (..)
  )
import Ouroboros.Consensus.Peras.Voting.Trace (TracePerasVoteForgingEvent (..))
import Ouroboros.Consensus.Protocol.Praos.AgentClient
  ( KESAgentClientTrace (..)
  )
import Ouroboros.Consensus.Storage.LeiosDB.Trace (TraceLeiosDb)
import Ouroboros.Network.Block (Tip)
import Ouroboros.Network.BlockFetch
  ( TraceFetchClientState
  , TraceLabelPeer
  )
import Ouroboros.Network.BlockFetch.Decision.Trace
  ( TraceDecisionEvent
  )
import Ouroboros.Network.KeepAlive (TraceKeepAliveClient)
import Ouroboros.Network.Tx (HasRawTxId)
import Ouroboros.Network.TxSubmission.Inbound.V2.Types
import Ouroboros.Network.TxSubmission.Outbound

{-------------------------------------------------------------------------------
  All tracers of a node bundled together
-------------------------------------------------------------------------------}

data Tracers' remotePeer localPeer blk f = Tracers
  { chainSyncClientTracer :: f (TraceLabelPeer remotePeer (TraceChainSyncClientEvent blk))
  , chainSyncServerHeaderTracer :: f (TraceLabelPeer remotePeer (TraceChainSyncServerEvent blk))
  , chainSyncServerBlockTracer :: f (TraceChainSyncServerEvent blk)
  , blockFetchDecisionTracer :: f (TraceDecisionEvent remotePeer (Header blk))
  , blockFetchClientTracer :: f (TraceLabelPeer remotePeer (TraceFetchClientState (Header blk)))
  , blockFetchServerTracer :: f (TraceLabelPeer remotePeer (TraceBlockFetchServerEvent blk))
  , leiosFetchClientTracer :: f (TraceLeiosFetchClientEvent remotePeer)
  , leiosFetchServerTracer :: f (TraceLabelPeer remotePeer TraceLeiosFetchServerEvent)
  , leiosNotifyClientTracer :: f (TraceLabelPeer remotePeer TraceLeiosNotifyClientEvent)
  , leiosDbTracer :: f TraceLeiosDb
  , leiosVoteStateTracer :: f TraceLeiosVoteState
  , leiosVotingTracer :: f TraceLeiosVoting
  , txInboundTracer ::
      f (TraceLabelPeer remotePeer (TraceTxSubmissionInbound (GenTxId blk) (GenTx blk)))
  , txOutboundTracer ::
      f (TraceLabelPeer remotePeer (TraceTxSubmissionOutbound (GenTxId blk) (GenTx blk)))
  , localTxSubmissionServerTracer :: f (TraceLocalTxSubmissionServerEvent blk)
  , txLogicTracer :: f (TraceTxLogic remotePeer (GenTxId blk) (GenTx blk))
  , txCountersTracer :: f TxSubmissionCounters
  , mempoolTracer :: f (TraceEventMempool blk)
  , perasCertDiffusionInboundTracer ::
      f (TraceLabelPeer remotePeer (TracePerasCertDiffusionInbound blk))
  , perasCertDiffusionOutboundTracer ::
      f (TraceLabelPeer remotePeer (TracePerasCertDiffusionOutbound blk))
  , perasVoteDiffusionInboundTracer ::
      f (TraceLabelPeer remotePeer (TracePerasVoteDiffusionInbound blk))
  , perasVoteDiffusionOutboundTracer ::
      f (TraceLabelPeer remotePeer (TracePerasVoteDiffusionOutbound blk))
  , perasCertInclusionTracer ::
      f (TracePerasCertInclusionEvent blk)
  , perasVoteForgingTracer :: f (TracePerasVoteForgingEvent blk)
  , forgeTracer :: f (TraceLabelCreds (TraceForgeEvent blk))
  , blockchainTimeTracer :: f (TraceBlockchainTimeEvent UTCTime)
  , forgeStateInfoTracer :: f (TraceLabelCreds (ForgeStateInfo blk))
  , keepAliveClientTracer :: f (TraceKeepAliveClient remotePeer)
  , consensusSanityCheckTracer :: f SanityCheckIssue
  , consensusErrorTracer :: f SomeException
  , gsmTracer :: f (TraceGsmEvent (Tip blk))
  , gddTracer :: f (TraceGDDEvent remotePeer blk)
  , csjTracer ::
      f (TraceLabelPeer remotePeer (CSJumping.TraceEventCsj remotePeer blk))
  , dbfTracer :: f (CSJumping.TraceEventDbf remotePeer)
  , kesAgentTracer :: f KESAgentClientTrace
  }

instance
  (forall a. Semigroup (f a)) =>
  Semigroup (Tracers' remotePeer localPeer blk f)
  where
  l <> r =
    Tracers
      { chainSyncClientTracer = f chainSyncClientTracer
      , chainSyncServerHeaderTracer = f chainSyncServerHeaderTracer
      , chainSyncServerBlockTracer = f chainSyncServerBlockTracer
      , blockFetchDecisionTracer = f blockFetchDecisionTracer
      , blockFetchClientTracer = f blockFetchClientTracer
      , blockFetchServerTracer = f blockFetchServerTracer
      , leiosFetchClientTracer = f leiosFetchClientTracer
      , leiosFetchServerTracer = f leiosFetchServerTracer
      , leiosNotifyClientTracer = f leiosNotifyClientTracer
      , leiosDbTracer = f leiosDbTracer
      , leiosVoteStateTracer = f leiosVoteStateTracer
      , leiosVotingTracer = f leiosVotingTracer
      , txInboundTracer = f txInboundTracer
      , txOutboundTracer = f txOutboundTracer
      , localTxSubmissionServerTracer = f localTxSubmissionServerTracer
      , txLogicTracer = f txLogicTracer
      , txCountersTracer = f txCountersTracer
      , mempoolTracer = f mempoolTracer
      , perasCertDiffusionInboundTracer = f perasCertDiffusionInboundTracer
      , perasCertDiffusionOutboundTracer = f perasCertDiffusionOutboundTracer
      , perasVoteDiffusionInboundTracer = f perasVoteDiffusionInboundTracer
      , perasVoteDiffusionOutboundTracer = f perasVoteDiffusionOutboundTracer
      , perasCertInclusionTracer = f perasCertInclusionTracer
      , perasVoteForgingTracer = f perasVoteForgingTracer
      , forgeTracer = f forgeTracer
      , blockchainTimeTracer = f blockchainTimeTracer
      , forgeStateInfoTracer = f forgeStateInfoTracer
      , keepAliveClientTracer = f keepAliveClientTracer
      , consensusSanityCheckTracer = f consensusSanityCheckTracer
      , consensusErrorTracer = f consensusErrorTracer
      , gsmTracer = f gsmTracer
      , gddTracer = f gddTracer
      , csjTracer = f csjTracer
      , dbfTracer = f dbfTracer
      , kesAgentTracer = f kesAgentTracer
      }
   where
    f ::
      forall a.
      Semigroup a =>
      (Tracers' remotePeer localPeer blk f -> a) -> a
    f prj = prj l <> prj r

-- | A record of 'Tracer's for the node.
type Tracers m remotePeer localPeer blk =
  Tracers' remotePeer localPeer blk (Tracer m)

-- | Use a 'nullTracer' for each of the 'Tracer's in 'Tracers'
nullTracers :: Monad m => Tracers m remotePeer localPeer blk
nullTracers =
  Tracers
    { chainSyncClientTracer = nullTracer
    , chainSyncServerHeaderTracer = nullTracer
    , chainSyncServerBlockTracer = nullTracer
    , blockFetchDecisionTracer = nullTracer
    , blockFetchClientTracer = nullTracer
    , blockFetchServerTracer = nullTracer
    , leiosFetchClientTracer = nullTracer
    , leiosFetchServerTracer = nullTracer
    , leiosNotifyClientTracer = nullTracer
    , leiosDbTracer = nullTracer
    , leiosVoteStateTracer = nullTracer
    , leiosVotingTracer = nullTracer
    , txInboundTracer = nullTracer
    , txOutboundTracer = nullTracer
    , localTxSubmissionServerTracer = nullTracer
    , mempoolTracer = nullTracer
    , perasCertDiffusionInboundTracer = nullTracer
    , perasCertDiffusionOutboundTracer = nullTracer
    , perasVoteDiffusionInboundTracer = nullTracer
    , perasVoteForgingTracer = nullTracer
    , perasVoteDiffusionOutboundTracer = nullTracer
    , perasCertInclusionTracer = nullTracer
    , forgeTracer = nullTracer
    , blockchainTimeTracer = nullTracer
    , forgeStateInfoTracer = nullTracer
    , keepAliveClientTracer = nullTracer
    , consensusSanityCheckTracer = nullTracer
    , consensusErrorTracer = nullTracer
    , gsmTracer = nullTracer
    , gddTracer = nullTracer
    , csjTracer = nullTracer
    , dbfTracer = nullTracer
    , kesAgentTracer = nullTracer
    , txLogicTracer = nullTracer
    , txCountersTracer = nullTracer
    }

showTracers ::
  ( Monad m
  , Show blk
  , Show (GenTx blk)
  , Show (Validated (GenTx blk))
  , Show (GenTxId blk)
  , Show (ApplyTxErr blk)
  , Show (Header blk)
  , Show (ForgeStateInfo blk)
  , Show (ForgeStateUpdateError blk)
  , Show (CannotForge blk)
  , Show (TxMeasurePhase1 blk)
  , Show (TxMeasurePhase2 blk)
  , Show (TxEbMeasure blk)
  , Show (PerasVote blk)
  , Show (PerasCert blk)
  , Show (PerasError blk)
  , Show remotePeer
  , HasRawTxId (GenTxId blk)
  , LedgerSupportsProtocol blk
  ) =>
  Tracer m String -> Tracers m remotePeer localPeer blk
showTracers tr =
  Tracers
    { chainSyncClientTracer = show >$< tr
    , chainSyncServerHeaderTracer = show >$< tr
    , chainSyncServerBlockTracer = show >$< tr
    , blockFetchDecisionTracer = show >$< tr
    , blockFetchClientTracer = show >$< tr
    , blockFetchServerTracer = show >$< tr
    , leiosFetchClientTracer = show >$< tr
    , leiosFetchServerTracer = show >$< tr
    , leiosNotifyClientTracer = show >$< tr
    , leiosDbTracer = show >$< tr
    , leiosVoteStateTracer = show >$< tr
    , leiosVotingTracer = show >$< tr
    , txInboundTracer = show >$< tr
    , txOutboundTracer = show >$< tr
    , localTxSubmissionServerTracer = show >$< tr
    , txLogicTracer = show >$< tr
    , txCountersTracer = show >$< tr
    , mempoolTracer = show >$< tr
    , perasCertDiffusionInboundTracer = show >$< tr
    , perasCertDiffusionOutboundTracer = show >$< tr
    , perasVoteDiffusionInboundTracer = show >$< tr
    , perasVoteDiffusionOutboundTracer = show >$< tr
    , perasCertInclusionTracer = show >$< tr
    , perasVoteForgingTracer = show >$< tr
    , forgeTracer = show >$< tr
    , blockchainTimeTracer = show >$< tr
    , forgeStateInfoTracer = show >$< tr
    , keepAliveClientTracer = show >$< tr
    , consensusSanityCheckTracer = show >$< tr
    , consensusErrorTracer = show >$< tr
    , gsmTracer = show >$< tr
    , gddTracer = show >$< tr
    , csjTracer = show >$< tr
    , dbfTracer = show >$< tr
    , kesAgentTracer = show >$< tr
    }

{-------------------------------------------------------------------------------
  Specific tracers
-------------------------------------------------------------------------------}

-- | Trace the forging of a block as a slot leader.
--
-- The flow of trace events here can be visualized as follows:
--
-- > TraceStartLeadershipCheck
-- >          |
-- >          +--- TraceSlotIsImmutable (leadership check failed)
-- >          |
-- >          +--- TraceBlockFromFuture (leadership check failed)
-- >          |
-- >  TraceBlockContext
-- >          |
-- >          +--- TraceNoLedgerState (leadership check failed)
-- >          |
-- >   TraceLedgerState
-- >          |
-- >          +--- TraceNoLedgerView (leadership check failed)
-- >          |
-- >   TraceLedgerView
-- >          |
-- >          +--- TraceForgeStateUpdateError (leadership check failed)
-- >          |
-- >          +--- TraceNodeCannotForge (leadership check failed)
-- >          |
-- >          +--- TraceNodeNotLeader
-- >          |
-- >   TraceNodeIsLeader
-- >          |
-- >          +--- TraceForgedInvalidBlock (invalid header)
-- >          |
-- >    TraceForgedBlock
-- >          |
-- >          +--- TraceDidntAdoptBlock
-- >          |
-- >          +--- TraceForgedInvalidBlock
-- >          |
-- >  TraceAdoptedBlock
data TraceForgeEvent blk
  = -- | Start of the leadership check
    --
    -- We record the current slot number.
    TraceStartLeadershipCheck SlotNo
  | -- | Leadership check failed: the tip of the ImmutableDB inhabits the
    -- current slot
    --
    -- This might happen in two cases.
    --
    --  1. the clock moved backwards, on restart we ignored everything from the
    --     VolatileDB since it's all in the future, and now the tip of the
    --     ImmutableDB points to a block produced in the same slot we're trying
    --     to produce a block in
    --
    --  2. k = 0 and we already adopted a block from another leader of the same
    --     slot.
    --
    -- We record both the current slot number as well as the tip of the
    -- ImmutableDB.
    --
    -- See also <https://github.com/IntersectMBO/ouroboros-network/issues/1462>
    TraceSlotIsImmutable SlotNo (Point blk) BlockNo
  | -- | Leadership check failed: the current chain contains a block from a slot
    -- /after/ the current slot
    --
    -- This can only happen if the system is under heavy load.
    --
    -- We record both the current slot number as well as the slot number of the
    -- block at the tip of the chain.
    --
    -- See also <https://github.com/IntersectMBO/ouroboros-network/issues/1462>
    TraceBlockFromFuture SlotNo SlotNo
  | -- | We found out to which block we are going to connect the block we are about
    -- to forge.
    --
    -- We record the current slot number, the block number of the block to
    -- connect to and its point.
    --
    -- Note that block number of the block we will try to forge is one more than
    -- the recorded block number.
    TraceBlockContext SlotNo BlockNo (Point blk)
  | -- | Leadership check failed: we were unable to get the ledger state for the
    -- point of the block we want to connect to
    --
    -- This can happen if after choosing which block to connect to the node
    -- switched to a different fork. We expect this to happen only rather
    -- rarely, so this certainly merits a warning; if it happens a lot, that
    -- merits an investigation.
    --
    -- We record both the current slot number as well as the point of the block
    -- we attempt to connect the new block to (that we requested the ledger
    -- state for).
    TraceNoLedgerState SlotNo (Point blk)
  | -- | We obtained a ledger state for the point of the block we want to
    -- connect to
    --
    -- We record both the current slot number as well as the point of the block
    -- we attempt to connect the new block to (that we requested the ledger
    -- state for).
    TraceLedgerState SlotNo (Point blk)
  | -- | Leadership check failed: we were unable to get the ledger view for the
    -- current slot number
    --
    -- This will only happen if there are many missing blocks between the tip of
    -- our chain and the current slot.
    --
    -- We record also the failure returned by 'forecastFor'.
    TraceNoLedgerView SlotNo OutsideForecastRange
  | -- | We obtained a ledger view for the current slot number
    --
    -- We record the current slot number.
    TraceLedgerView SlotNo
  | -- | Updating the forge state failed.
    --
    -- For example, the KES key could not be evolved anymore.
    --
    -- We record the error returned by 'updateForgeState'.
    TraceForgeStateUpdateError SlotNo (ForgeStateUpdateError blk)
  | -- | We did the leadership check and concluded that we should lead and forge
    -- a block, but cannot.
    --
    -- This should only happen rarely and should be logged with warning severity.
    --
    -- Records why we cannot forge a block.
    TraceNodeCannotForge SlotNo (CannotForge blk)
  | -- | We did the leadership check and concluded we are not the leader
    --
    -- We record the current slot number
    TraceNodeNotLeader SlotNo
  | -- | We did the leadership check and concluded we /are/ the leader
    --
    -- The node will soon forge; it is about to read its transactions from the
    -- Mempool. This will be followed by TraceForgedBlock.
    TraceNodeIsLeader SlotNo
  | -- | We ticked the ledger state for the slot of the to-be-forged block.
    --
    -- We record the current slot number and the point of the block we attempt
    -- to connect the new block to.
    TraceForgeTickedLedgerState SlotNo (Point blk)
  | -- | We acquired a mempool snapshot.
    --
    -- We record the the point of the state we are starting from (ie the point
    -- from 'TraceLedgerState') and point the mempool had most last synced wrt.
    TraceForgingMempoolSnapshot SlotNo (Point blk) (ChainHash blk) SlotNo
  | -- | We start preparing the block for this slot, on this tip.
    TraceStartPreparing SlotNo (Point blk)
  | -- | We selected the transactions of the block for this slot and of the
    -- endorser block it announces, which ends preparing it.
    TracePreparedTxs SlotNo (TransactionsToForge blk)
  | -- | We forge the block prepared for this slot. 'TraceForgedBlock' follows
    -- once it is forged.
    TraceStartForgePrepared SlotNo
  | -- | No block is prepared for this slot on its predecessor, so we forge one
    -- with only the transactions it carries itself, which certifies and
    -- announces nothing. 'TraceForgedBlock' follows once it is forged.
    TraceStartForgeUnprepared SlotNo
  | -- | We forged a block
    --
    -- We record the current slot number, the point of the predecessor, the block
    -- itself, the measure of its transactions, and the hash of the endorser
    -- block that it certifies, which its predecessor announced, if it contains a
    -- Leios certificate.
    --
    -- This will be followed by one of three messages:
    --
    -- * TraceAdoptedBlock (normally)
    -- * TraceDidntAdoptBlock (rarely)
    -- * TraceForgedInvalidBlock (hopefully never -- this would indicate a bug)
    TraceForgedBlock SlotNo (Point blk) blk (TxMeasure blk) (Maybe EndorserBlockHash)
  | -- | The block in this slot cannot certify an endorser block, because
    -- 'leiosAnnouncementToCertify' gives this reason.
    --
    -- The node checks this when it prepares a block for a slot it leads.
    TraceNotCertifiable SlotNo NotCertifiable
  | -- | The block in this slot can certify the endorser block that the block
    -- at this point announces. But the node did not aggregate a quorum of
    -- votes for it before the vote deadline ('voteUntil'), so it has no
    -- certificate and the forged block certifies nothing.
    TraceNoLeiosCert (RealPoint blk)
  | -- | The node aggregated a certificate of the endorser block at this point,
    -- but does not hold its closure, so the node could not select a block
    -- certifying it, and the forged block certifies nothing.
    TraceNoEndorserBlock LeiosPoint
  | -- | The node aggregated a certificate of the endorser block at this point,
    -- and holds its closure, but the closure does not apply, so the node could
    -- not select a block certifying it, and the forged block certifies nothing.
    TraceEndorserBlockNotApplicable LeiosPoint ApplyEndorserBlockError
  | -- | Applying the closure of the endorser block at this point ran into the
    -- slot, so the block certifies it without transactions.
    TraceEndorserBlockCutShort LeiosPoint
  | -- | The closure of the endorser block at this point applied, so the block
    -- certifies it.
    TraceCertifying LeiosPoint
  | -- | We forged an endorser block.
    TraceForgedEndorserBlock
      -- | The current slot.
      SlotNo
      -- | The hash of the ranking block that announces the endorser block.
      (HeaderHash blk)
      -- | The endorser block.
      EndorserBlock
      -- | The total endorser-block measure of the transactions selected for it.
      (TxEbMeasure blk)
  | -- | We did not adopt the block we produced, but the block was valid. We
    -- must have adopted a block that another leader of the same slot produced
    -- before we got the chance of adopting our own block. This is very rare,
    -- this warrants a warning.
    TraceDidntAdoptBlock SlotNo blk
  | -- | We did not adopt the block we produced, because the adoption thread
    -- died.  Most likely because of an async exception.
    TraceAdoptionThreadDied SlotNo blk
  | -- | We forged a block that is invalid according to the ledger in the
    -- ChainDB. This means there is an inconsistency between the mempool
    -- validation and the ledger validation. This is a serious error!
    --
    -- Or we forged a block with an invalid header, before announcing or adding
    -- it. This is a bug in forging the header.
    TraceForgedInvalidBlock SlotNo blk (ExtValidationError blk)
  | -- | We adopted the block we produced, we also trace the transactions
    -- that were adopted.
    TraceAdoptedBlock SlotNo blk [Validated (GenTx blk)]

deriving instance
  ( LedgerSupportsProtocol blk
  , Eq blk
  , Eq (Validated (GenTx blk))
  , Eq (ForgeStateUpdateError blk)
  , Eq (CannotForge blk)
  , Eq (TxMeasurePhase1 blk)
  , Eq (TxMeasurePhase2 blk)
  , Eq (TxEbMeasure blk)
  , Eq (PerasError blk)
  ) =>
  Eq (TraceForgeEvent blk)
deriving instance
  ( LedgerSupportsProtocol blk
  , Show blk
  , Show (Validated (GenTx blk))
  , Show (ForgeStateUpdateError blk)
  , Show (CannotForge blk)
  , Show (TxMeasurePhase1 blk)
  , Show (TxMeasurePhase2 blk)
  , Show (TxEbMeasure blk)
  , Show (PerasError blk)
  ) =>
  Show (TraceForgeEvent blk)

-- | Label a forge-related trace event with the label associated with its
-- credentials.
--
-- This is useful when a node is running with multiple sets of credentials.
data TraceLabelCreds a = TraceLabelCreds Text a
  deriving (Eq, Show, Functor)
