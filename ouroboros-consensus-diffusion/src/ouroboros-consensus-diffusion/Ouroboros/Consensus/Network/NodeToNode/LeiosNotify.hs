{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | The node's LeiosNotify client and server, and what the node-to-node
-- wiring needs to run them.
module Ouroboros.Consensus.Network.NodeToNode.LeiosNotify
  ( leiosNotifyClient
  , leiosNotifyMiniProtocol
  , pruneLeiosNotifyToImmTip
  , leiosNotifyServer
  , withLeiosNotifyClientState
  ) where

import Cardano.Network.NodeToNode (addSafetyMargin)
import Cardano.Network.PeerSelection (PeerTrustable)
import Control.Monad.Except (Except, runExcept, runExceptT)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime (BlockchainTime (..), SystemTime (..))
import Ouroboros.Consensus.Config (TopLevelConfig)
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory)
import Ouroboros.Consensus.Ledger.SupportsProtocol (LedgerSupportsProtocol)
import Ouroboros.Consensus.Leios.AnnounceState (AnnounceState, pruneAnnounceState)
import Ouroboros.Consensus.Leios.NotifyLog
  ( Notification (..)
  , NotifyLog
  , flushVotesNotifyLog
  , nextNotifyLog
  , notifyLogStart
  )
import Ouroboros.Consensus.Leios.Types (LeiosPoint, LeiosVote (..))
import Ouroboros.Consensus.Leios.VoteState
  ( AddVoteResult (..)
  , VoteState
  , addVote
  , pruneCertificates
  )
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client.InFutureCheck
  ( ClockSkew
  , SomeHeaderInFutureCheck
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
  ( OfferedHalves (..)
  , PeerOffer (..)
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( AnnouncingHeader (ancHeader)
  , ValidAnnouncement
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.State
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Server
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Type
import Ouroboros.Consensus.Network.LeiosNotify
  ( leiosNotifyMiniProtocolNum
  , leiosNotifyPipelineDepth
  )
import Ouroboros.Consensus.Storage.ChainDB.API (ChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.ControlMessage (ControlMessageSTM)
import Ouroboros.Network.Mux
  ( MiniProtocol (..)
  , MiniProtocolLimits (..)
  , MiniProtocolWithExpandedCtx
  , RunMiniProtocolWithExpandedCtx
  , StartOnDemandOrEagerly (..)
  , symmetricLimits
  )

-- | The node's LeiosNotify client. It checks each reply against the peer's
-- state, which it updates, and disconnects the peer if a check fails.
leiosNotifyClient ::
  forall m blk.
  ( IOLike m
  , LedgerSupportsProtocol blk
  , ConvertRawHash blk
  , HasHardForkHistory blk
  ) =>
  TopLevelConfig blk ->
  ChainDB m blk ->
  AnnounceState m blk ->
  VoteState m blk ->
  BlockchainTime m ->
  SystemTime m ->
  SomeHeaderInFutureCheck m blk ->
  ClockSkew ->
  -- | what to do with an announcement new to the node that proves no
  -- equivocation, within the transaction that accepts it
  (ValidAnnouncement blk -> STM m ()) ->
  -- | record an offer the peer made
  (LeiosPoint -> PeerOffer -> m ()) ->
  ControlMessageSTM m ->
  StrictTVar m (LeiosNotifyPeerState blk) ->
  LeiosNotifyClientPeerPipelined LeiosPoint (Header blk) LeiosVote m ()
leiosNotifyClient
  cfg
  chainDB
  announceState
  voteState
  btime
  systemTime
  chainSyncFutureCheck
  maxClockSkew
  onNewAnnouncement
  recordOffer
  controlMessageSTM
  stateVar =
    leiosNotifyClientPeerHandlingReplies
      leiosNotifyPipelineDepth
      ( awaitImmTipCanForecastNow
          cfg
          (ChainDB.getImmutableLedger chainDB)
          (getCurrentSlot btime)
      )
      controlMessageSTM
      ( \case
          MsgLeiosBlockAnnouncement hdr -> do
            (immLedger, st) <-
              atomically $ (,) <$> ChainDB.getImmutableLedger chainDB <*> readTVar stateVar
            st' <-
              either throwIO pure
                =<< runExceptT
                  ( onLeiosNotifyAnnouncement
                      systemTime
                      chainSyncFutureCheck
                      cfg
                      announceState
                      onNewAnnouncement
                      immLedger
                      st
                      hdr
                  )
            -- This client's replies are handled sequentially. Only the pruners
            -- can change its peer state during validation, so reapplying their
            -- latest cutoffs preserves those concurrent changes.
            atomically $ do
              latest <- readTVar stateVar
              writeTVar stateVar $!
                pruneLeiosNotifyPeerVotes (lnpsVotesPrunedAt latest) $
                  pruneLeiosNotifyPeerState (lnpsPruneSlot latest) st'
          MsgLeiosBlockOffer point claimed -> do
            atomically $ do
              immLedger <- ChainDB.getImmutableLedger chainDB
              checkAndUpdate_ $ checkLeiosBlockOffer cfg immLedger point claimed
            recordOffer point $ MkPeerOffer SNothing (OfferedBody claimed)
          MsgLeiosBlockTxsOffer point -> do
            atomically $ checkAndUpdate_ $ checkLeiosClosureOffer point
            recordOffer point $ MkPeerOffer SNothing OfferedClosure
          MsgLeiosVotes votes -> do
            now <- systemTimeCurrent systemTime
            accepted <- atomically $ do
              immLedger <- ChainDB.getImmutableLedger chainDB
              checkAndUpdate $ checkLeiosVotes cfg maxClockSkew immLedger now votes
            for_ accepted $ \vote@MkAcceptedVote{acceptedVote, voteElectionSlot} ->
              addVote voteState systemTime vote >>= \case
                Added{} -> pure ()
                VoteInvalid reason ->
                  throwIO $ ExnLeiosInvalidVote acceptedVote voteElectionSlot reason
                ArrivedTooLate -> pure ()
                AlreadyKnown -> pure ()
                NotAnnounced -> pure ()
          MsgCanceled -> pure ()
      )
   where
    checkAndUpdate ::
      Exception e =>
      (LeiosNotifyPeerState blk -> Except e (LeiosNotifyPeerState blk, a)) ->
      STM m a
    checkAndUpdate judge = do
      result <- stateTVar stateVar $ \st -> case runExcept (judge st) of
        Left e -> (Left e, st)
        Right (st', a) -> (Right a, st')
      either throwSTM pure result

    checkAndUpdate_ ::
      Exception e =>
      (LeiosNotifyPeerState blk -> Except e (LeiosNotifyPeerState blk)) ->
      STM m ()
    checkAndUpdate_ judge = checkAndUpdate (fmap (,()) . judge)

-- | The node's LeiosNotify server, which relays the node's 'NotifyLog' to one
-- downstream peer, from the log's oldest notification on.
leiosNotifyServer ::
  IOLike m =>
  NotifyLog m blk ->
  m (LeiosNotifyServerPeerLookahead LeiosPoint (Header blk) LeiosVote m)
leiosNotifyServer notifyLog = do
  requests <- newTVarIO (0 :: Int)
  cursorVar <- newTVarIO notifyLogStart
  leiosNotifyServerPeerLookahead
    (increment requests)
    (serveNext requests cursorVar)
 where
  increment requests = atomically $ do
    n <- readTVar requests
    if n >= leiosNotifyPipelineDepth
      then pure ExcessiveRequests
      else do
        writeTVar requests (n + 1)
        pure NotExcessiveRequests

  serveNext requests cursorVar = do
    (n, cursor) <- nextNotifyLog notifyLog =<< readTVar cursorVar
    (msg, cursor') <- case n of
      NotifyAnnouncement anc ->
        pure (MsgLeiosBlockAnnouncement (ancHeader anc), cursor)
      NotifyVote v -> do
        (votes, cursor') <- flushVotesNotifyLog notifyLog (maxLeiosVotesPerMessage - 1) cursor
        pure (MsgLeiosVotes $ v :| votes, cursor')
      NotifyBlockOffer point size ->
        pure (MsgLeiosBlockOffer point size, cursor)
      NotifyBlockTxsOffer point ->
        pure (MsgLeiosBlockTxsOffer point, cursor)
    writeTVar cursorVar cursor'
    modifyTVar requests (subtract 1)
    pure msg

-- | Run the given action with a fresh LeiosNotify client state, registered
-- under the peer for as long as the action runs.
withLeiosNotifyClientState ::
  (IOLike m, Ord peer, NoThunks (Header blk)) =>
  StrictTVar m (Map peer (StrictTVar m (LeiosNotifyPeerState blk))) ->
  peer ->
  (StrictTVar m (LeiosNotifyPeerState blk) -> m a) ->
  m a
withLeiosNotifyClientState statesVar peer =
  bracket
    ( atomically $ do
        stateVar <- newTVar emptyLeiosNotifyPeerState
        modifyTVar statesVar (Map.insert peer stateVar)
        pure stateVar
    )
    (\_stateVar -> atomically $ modifyTVar statesVar (Map.delete peer))

-- | Prune every LeiosNotify client's announcements, offers and vote dedup
-- records, the node's 'AnnounceState', and the certificates of its 'VoteState',
-- to the immutable tip's slot. Vote dedup records will normally have been
-- pruned earlier by 'pruneLeiosNotifyPeerVotes' at their receive deadlines.
--
-- Each peer is pruned in its own transaction, so activity on one peer cannot
-- invalidate the work of pruning the others. Global announcements and
-- certificates are pruned together, keeping their cutoffs in sync.
pruneLeiosNotifyToImmTip ::
  (IOLike m, ConvertRawHash blk, GetHeader blk) =>
  AnnounceState m blk ->
  VoteState m blk ->
  StrictTVar m (Map peer (StrictTVar m (LeiosNotifyPeerState blk))) ->
  SlotNo ->
  m ()
pruneLeiosNotifyToImmTip announceState voteState statesVar immTipSlot = do
  states <- atomically $ readTVar statesVar
  for_ states $ \stateVar ->
    atomically $ modifyTVar stateVar (pruneLeiosNotifyPeerState immTipSlot)
  atomically $ do
    pruneAnnounceState announceState immTipSlot
    pruneCertificates voteState immTipSlot

-- | LeiosNotify as a node-to-node mini-protocol.
leiosNotifyMiniProtocol ::
  RunMiniProtocolWithExpandedCtx mode addr PeerTrustable b m a c ->
  MiniProtocolWithExpandedCtx mode addr PeerTrustable b m a c
leiosNotifyMiniProtocol run =
  MiniProtocol
    { miniProtocolNum = leiosNotifyMiniProtocolNum
    , miniProtocolStart = StartOnDemand
    , miniProtocolLimits = symmetricLimits leiosNotifyProtocolLimits
    , miniProtocolRun = run
    }

-- | The ingress queue must hold a reply to every request the client may leave
-- outstanding, each as large as 'maxLeiosNotifyReplyBytes' allows; the
-- server's, which only receives requests, needs far less.
leiosNotifyProtocolLimits :: MiniProtocolLimits
leiosNotifyProtocolLimits =
  MiniProtocolLimits
    { maximumIngressQueue =
        addSafetyMargin $ leiosNotifyPipelineDepth * fromIntegral maxLeiosNotifyReplyBytes
    }
