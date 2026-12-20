{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests of the node's LeiosNotify client and server, run over real
-- connections against peers run by the Leios node-vs-environment tests.
module Test.Consensus.Leios.LeiosNotify.Node (tests) where

import Cardano.Crypto.DSIGN.Class (signDSIGN)
import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Crypto.Leios (LeiosCommittee, LeiosSeatId (..), LeiosSigningKey)
import Cardano.Network.Diffusion.Configuration (defaultNodeTxSubmissionConfig)
import Cardano.Network.NodeToNode
  ( MiniProtocolParameters
  , TxSubmissionLogicVersion (..)
  , mkDefaultMiniProtocolParameters
  )
import Cardano.Network.NodeToNode.Version (NodeToNodeVersion (..))
import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI (DiffTime)
import Control.Monad.Class.MonadTimer.SI (threadDelay, timeout)
import Control.Monad.Except (runExcept)
import Control.Monad.IOSim (IOSim, runSimOrThrow)
import Control.Tracer (nullTracer)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Short as SBS
import Data.Foldable (for_)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Ratio ((%))
import qualified Data.Set as Set
import Data.Word (Word16, Word8)
import Ouroboros.Consensus.Block (SlotNo (..), blockHash)
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime (..), addRelTime)
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint (..)
  , LeiosVote (..)
  , toRankingBlockHash
  )
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client.InFutureCheck as InFutureCheck
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client
import qualified Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements as Announcements
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( defaultLeiosAnnouncementAgeLimits
  , maxAnnouncementAgeRecv
  , mkLeiosAnnouncementAgeLimits
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.State
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Server
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Type
import Ouroboros.Consensus.Network.LeiosNotify
  ( leiosNotifyMiniProtocolNum
  , leiosNotifyPipelineDepth
  , runLookaheadFixedSenderPeerWithLimits
  )
import qualified Ouroboros.Consensus.Network.NodeToNode as NTN
import Ouroboros.Consensus.Node.ExitPolicy (NodeToNodeInitiatorResult)
import Ouroboros.Consensus.NodeKernel (getLeiosNotifyClientStates)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import qualified Ouroboros.Consensus.Util.IOLike as IOLike
import Ouroboros.Network.Channel (Channel)
import Ouroboros.Network.Driver.Limits (ProtocolLimitFailure (..))
import Ouroboros.Network.Driver.Simple (DecoderFailure)
import Ouroboros.Network.Mux
  ( MiniProtocol (..)
  , TemperatureBundle (..)
  , WithProtocolTemperature (..)
  )
import Test.Cardano.Crypto.Leios.Gen (TestSeatType (..), mkCommitteeFromTestSeats)
import Test.Consensus.Leios.Environment
import Test.Consensus.Leios.LeiosNotify.Protocol
  ( ExcessiveOutcome (..)
  , WhetherDisconnected (..)
  , runPipelinedClient
  , sizeLimits
  )
import Test.Consensus.Leios.NodeUnderTest
import Test.Consensus.Leios.TestBlock
import Test.QuickCheck (Property, conjoin, counterexample, once, (===))
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "node vs environment"
    [ testCase "the node's client keeps its pipeline full, and quits when the node demotes the peer" $
        runSimOrThrow (timeout 100 nodeClientKeepsPipelineFull)
          @?= Just (NodeClientOutcome leiosNotifyPipelineDepth)
    , testCase "the node's client keeps requesting as replies arrive" $
        runSimOrThrow (timeout 100 nodeClientRefillsPipeline)
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 6))
    , testCase "the node's client disconnects a peer that cancels a request unprompted" $
        runSimOrThrow (timeout 100 nodeClientUnpromptedCancel)
          @?= Just (NodeClientDisconnected UnexpectedCancel)
    , testCase "the node's client sends no request until its immutable tip can forecast to now" $
        runSimOrThrow (timeout 100 nodeClientGated) @?= Just 0
    , testCase "the node's client accepts a valid announcement" $
        runSimOrThrow (timeout 100 (nodeClientAgainstAnnouncements [ann 1 (firstLeiosBlock 0)]))
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 1))
    , testCase "the node's client accepts two announcements for one election" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstAnnouncements
                [ann 1 (firstLeiosBlock 0), ann 2 (forkLeiosBlock (firstLeiosBlock 0))]
          )
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 2))
    , testCase "the node's client accepts an announcement whose counter is below its immutable tip's" $
        runSimOrThrow
          (timeout 100 (nodeClientAgainstAnnouncements [setCounterBelowImmTips (ann 1 (firstLeiosBlock 0))]))
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 1))
    , testCase
        "the node's client counts an announcement whose counter is below its immutable tip's toward its election"
        $ runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstAnnouncements
                [ setCounterBelowImmTips (ann 1 (firstLeiosBlock 0))
                , ann 2 (forkLeiosBlock (firstLeiosBlock 0))
                , ann 3 (forkLeiosBlock (forkLeiosBlock (firstLeiosBlock 0)))
                ]
          )
          @?= Just (NodeClientDisconnected AnnouncementThird)
    , testCase "the node's client disconnects a peer that repeats an announcement" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstAnnouncements [ann 1 (firstLeiosBlock 0), ann 1 (firstLeiosBlock 0)]
          )
          @?= Just (NodeClientDisconnected AnnouncementRepeated)
    , testCase "the node's client disconnects a peer that announces a third time in one election" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstAnnouncements
                [ ann 1 (firstLeiosBlock 0)
                , ann 2 (forkLeiosBlock (firstLeiosBlock 0))
                , ann 3 (forkLeiosBlock (forkLeiosBlock (firstLeiosBlock 0)))
                ]
          )
          @?= Just (NodeClientDisconnected AnnouncementThird)
    , testCase "the node's client disconnects a peer that relays a header without an announcement" $
        runSimOrThrow (timeout 100 (nodeClientAgainstAnnouncements [firstLeiosBlock 0]))
          @?= Just (NodeClientDisconnected AnnouncementMissing)
    , testCase "the node's client disconnects a peer that relays an invalid announcing header" $
        runSimOrThrow
          (timeout 100 (nodeClientAgainstAnnouncements [setInvalid (ann 1 (firstLeiosBlock 0))]))
          @?= Just (NodeClientDisconnected AnnouncementInvalid)
    , testCase "the node's client disconnects a peer that relays a far-future announcement" $
        runSimOrThrow
          (timeout 100 (nodeClientAgainstAnnouncements [ann 1 (setSlot 1000 (firstLeiosBlock 0))]))
          @?= Just (NodeClientDisconnected AnnouncementInFuture)
    , testCase "the node's client disconnects a peer that relays a too-old announcement" $
        runSimOrThrow (timeout 1000 nodeClientTooOld)
          @?= Just (NodeClientDisconnected AnnouncementTooOld)
    , testCase
        "the node's client disconnects a peer that relays an announcement older than its configured limit"
        $ runSimOrThrow (timeout 1000 nodeClientOlderThanConfigured)
          @?= Just (NodeClientDisconnected AnnouncementTooOld)
    , testCase "the node prunes its clients' state as its immutable tip advances" $
        runSimOrThrow (timeout 1000 nodePrunesClientState) @?= Just ((1, 1, 1, 1), (0, 0, 0, 0))
    , testProperty "vote dedup records last through the receive deadline, including grace" $
        once $
          runSimOrThrow voteDedupDeadline
    , testCase "the node prunes vote dedup records without advancing its immutable tip" $
        runSimOrThrow (timeout 1000 nodePrunesVoteDedup)
          @?= Just ((1, 0, 0, 1), (1, 0, 0, 0))
    , testCase "an announcement being validated does not restore pruned vote dedup records" $
        runSimOrThrow
          ( timeout 1000 $
              nodePrunesClientStateWith
                []
                (\_node -> threadDelay 67)
                [(69.5, MsgLeiosBlockAnnouncement (ltbHeader (ann 2 (setSlot 71 (firstLeiosBlock 0)))))]
          )
          @?= Just ((1, 0, 0, 1), (2, 0, 0, 0))
    , testCase "the node's client accepts an offer of an endorser block its peer announced" $
        runSimOrThrow (timeout 100 (nodeClientAgainstOffers [MsgLeiosBlockOffer someOfferedPoint 1000]))
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 2))
    , testCase "the node's client disconnects a peer that offers an endorser block it never announced" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstOffers
                [MsgLeiosBlockOffer (MkLeiosPoint (SlotNo 1) (UnsafeHash (SBS.replicate 32 2))) 1000]
          )
          @?= Just (NodeClientDisconnected OfferWithoutAnnouncement)
    , testCase "the node's client disconnects a peer that repeats a body offer" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstOffers
                [MsgLeiosBlockOffer someOfferedPoint 1000, MsgLeiosBlockOffer someOfferedPoint 1000]
          )
          @?= Just (NodeClientDisconnected OfferRepeated)
    , testCase "the node's client disconnects a peer that offers an empty endorser block" $
        runSimOrThrow (timeout 100 (nodeClientAgainstOffers [MsgLeiosBlockOffer someOfferedPoint 0]))
          @?= Just (NodeClientDisconnected OfferBadSize)
    , testCase
        "the node's client disconnects a peer that offers an endorser block bigger than the ledger allows"
        $ runSimOrThrow
          (timeout 100 (nodeClientAgainstOffers [MsgLeiosBlockOffer someOfferedPoint (maxEbBodySize + 1)]))
          @?= Just (NodeClientDisconnected OfferBadSize)
    , testCase
        "the node's client disconnects a peer that offers an endorser block older than its immutable tip"
        $ runSimOrThrow (timeout 1000 (nodeClientOfferTooOld (MsgLeiosBlockOffer someOfferedPoint 1000)))
          @?= Just (NodeClientDisconnected OfferTooOld)
    , testCase "the node's client accepts a closure offer of an endorser block its peer announced" $
        runSimOrThrow (timeout 100 (nodeClientAgainstOffers [MsgLeiosBlockTxsOffer someOfferedPoint]))
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 2))
    , testCase "the node's client accepts a body offer and a closure offer of one endorser block" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstOffers
                [MsgLeiosBlockTxsOffer someOfferedPoint, MsgLeiosBlockOffer someOfferedPoint 1000]
          )
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 3))
    , testCase
        "the node's client disconnects a peer that closure-offers an endorser block it never announced"
        $ runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstOffers
                [MsgLeiosBlockTxsOffer (MkLeiosPoint (SlotNo 1) (UnsafeHash (SBS.replicate 32 2)))]
          )
          @?= Just (NodeClientDisconnected ClosureOfferWithoutAnnouncement)
    , testCase "the node's client disconnects a peer that repeats a closure offer" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstOffers
                [MsgLeiosBlockTxsOffer someOfferedPoint, MsgLeiosBlockTxsOffer someOfferedPoint]
          )
          @?= Just (NodeClientDisconnected ClosureOfferRepeated)
    , testCase
        "the node's client disconnects a peer that closure-offers an endorser block older than its immutable tip"
        $ runSimOrThrow (timeout 1000 (nodeClientOfferTooOld (MsgLeiosBlockTxsOffer someOfferedPoint)))
          @?= Just (NodeClientDisconnected OfferTooOld)
    , testCase "the node's client accepts a vote within its window" $
        runSimOrThrow
          ( timeout
              100
              (nodeClientAgainstSchedule [(5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock 0]))])
          )
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 2))
    , testCase "the node's client accepts votes from different seats in one slot" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstSchedule
                [(5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock 0, voteFor someAnnouncingBlock 1]))]
          )
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 2))
    , testCase "the node's client accepts a vote from every committee seat in one slot" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstSchedule
                [ (5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock seat | seat <- [0 .. 15]]))
                , (5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock 16]))
                ]
          )
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 3))
    , testCase "the node's client rejects nonexistent seats even for an announcement the node ignores" $
        for_ [(at, seat) | at <- [5, 10], seat <- [fromIntegral (length seatKeys), maxBound]] $ \(at, seat) ->
          assertEqual
            (show (at, seat))
            (Just (NodeClientDisconnected VoteSeatNotResolvable))
            ( runSimOrThrow $
                timeout 100 $
                  nodeClientAgainstSchedule
                    [ (0, MsgLeiosBlockAnnouncement (ltbHeader ignoredAnnouncingBlock))
                    ,
                      ( at
                      , MsgLeiosVotes $
                          NE.fromList [(voteFor ignoredAnnouncingBlock 0){voteSeatId = LeiosSeatId seat}]
                      )
                    ]
            )
    , testCase "the node's client rejects repeated votes even when the node ignores their announcement" $
        for_ [False, True] $ \inOneMessage ->
          let vote = voteFor ignoredAnnouncingBlock 0
              votes =
                if inOneMessage
                  then [MsgLeiosVotes (NE.fromList [vote, vote])]
                  else replicate 2 (MsgLeiosVotes (NE.fromList [vote]))
           in assertEqual
                (show inOneMessage)
                (Just (NodeClientDisconnected VoteRepeated))
                ( runSimOrThrow $
                    timeout 100 $
                      nodeClientAgainstSchedule $
                        (0, MsgLeiosBlockAnnouncement (ltbHeader ignoredAnnouncingBlock))
                          : [(5, msg) | msg <- votes]
                )
    , testCase "the node's client rejects repeated votes already received on another connection" $
        runSimOrThrow (timeout 100 nodeClientRepeatsKnownVote)
          @?= Just
            ( NodeClientOutcome (leiosNotifyPipelineDepth + 2)
            , NodeClientDisconnected VoteRepeated
            )
    , testCase "the node's client disconnects a peer that votes for an announcement it never sent" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstSchedule
                [(5, MsgLeiosVotes (NE.fromList [voteFor (ann 2 (successorLeiosBlock (firstLeiosBlock 0))) 0]))]
          )
          @?= Just (NodeClientDisconnected VoteWithoutAnnouncement)
    , testCase "the node's client disconnects a peer that relays two votes from one seat in one slot" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstSchedule
                [ (0, MsgLeiosBlockAnnouncement (ltbHeader equivocation))
                , (5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock 0]))
                , (5, MsgLeiosVotes (NE.fromList [voteFor equivocation 0]))
                ]
          )
          @?= Just (NodeClientDisconnected VoteRepeated)
    , testCase "the node's client disconnects a peer that relays a vote too early" $
        runSimOrThrow
          ( timeout
              100
              (nodeClientAgainstSchedule [(1.5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock 0]))])
          )
          @?= Just (NodeClientDisconnected VoteTooEarly)
    , testCase "the node's client disconnects a peer that relays a vote too late" $
        runSimOrThrow
          ( timeout
              200
              (nodeClientAgainstSchedule [(100, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock 0]))])
          )
          @?= Just (NodeClientDisconnected VoteTooLate)
    , testCase "the node's client disconnects a peer whose votes message holds more than the most votes" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstSchedule
                [(5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock seat | seat <- [0 .. 16]]))]
          )
          @?= Just (NodeClientDisconnected Undecodable)
    , testCase "the node's client accepts a votes message holding the most votes" $
        runSimOrThrow
          ( timeout 100 $
              nodeClientAgainstSchedule
                [(5, MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock seat | seat <- [0 .. 15]]))]
          )
          @?= Just (NodeClientOutcome (leiosNotifyPipelineDepth + 2))
    , testCase "the node's server cancels a peer's outstanding requests when the peer quits" $
        runSimOrThrow (timeout 100 nodeServerCancels) @?= Just (NodeServerOutcome 0)
    , testCase "the node's server disconnects a peer that exceeds the pipelining bound" $
        runSimOrThrow (timeout 100 nodeServerExcessive) @?= Just (ExcessiveOutcome Disconnected)
    , testCase "the node runs LeiosNotify from NodeToNodeV_16 on, and not before" $
        for_ [minBound .. maxBound] $ \ntnVersion ->
          let runs = ntnVersion >= NodeToNodeV_16
           in assertEqual
                (show ntnVersion)
                (Just (runs, runs))
                (runSimOrThrow (timeout 100 (nodeRunsLeiosNotify ntnVersion)))
    ]

-- | The node's LeiosNotify client on the connection.
nodeLeiosNotifyClient ::
  NodeVsEnvConnection (IOSim s) ->
  IOSim s (STM (IOSim s) (Either SomeException NodeToNodeInitiatorResult))
nodeLeiosNotifyClient conn =
  maybe (throwIO $ userError "the node does not run a LeiosNotify client") pure $
    Map.lookup leiosNotifyMiniProtocolNum (connNodeInitiators conn)

-- | The node's LeiosNotify server on the connection.
nodeLeiosNotifyServer ::
  NodeVsEnvConnection (IOSim s) -> IOSim s (STM (IOSim s) (Either SomeException ()))
nodeLeiosNotifyServer conn =
  maybe (throwIO $ userError "the node does not run a LeiosNotify server") pure $
    Map.lookup leiosNotifyMiniProtocolNum (connNodeResponders conn)

data NodeClientOutcome
  = -- | how many requests the peer received
    NodeClientOutcome Int
  | NodeClientDisconnected DisconnectReason
  deriving (Eq, Show)

data DisconnectReason
  = UnexpectedCancel
  | ExceededSize
  | ExceededTime
  | Undecodable
  | AnnouncementMissing
  | AnnouncementRepeated
  | AnnouncementThird
  | AnnouncementInvalid
  | AnnouncementTooOld
  | AnnouncementInFuture
  | OfferWithoutAnnouncement
  | OfferBadSize
  | OfferRepeated
  | ClosureOfferWithoutAnnouncement
  | ClosureOfferRepeated
  | OfferTooOld
  | VoteWithoutAnnouncement
  | VoteRepeated
  | VoteTooEarly
  | VoteTooLate
  | VoteOutsideHorizon
  | VoteSeatNotResolvable
  | VoteInvalid
  | OfferOutsideHorizon
  deriving (Eq, Show)

-- | Why the node's client disconnected its peer, if it did so on purpose.
disconnectReason :: SomeException -> Maybe DisconnectReason
disconnectReason e
  | Just ExnLeiosNotifyUnexpectedCancel <- fromException e = Just UnexpectedCancel
  | Just (_ :: DecoderFailure) <- fromException e = Just Undecodable
  | Just (lf :: ProtocolLimitFailure) <- fromException e = Just $ case lf of
      ExceededSizeLimit{} -> ExceededSize
      ExceededTimeLimit{} -> ExceededTime
  | Just (exn :: ExnLeiosNotifyInvalidAnnouncement Blk) <- fromException e = Just $ case exn of
      ExnLeiosNotifyAnnouncementMissing -> AnnouncementMissing
      ExnLeiosNotifyInvalidAnnouncement err -> case err of
        Announcements.ErrRepeat -> AnnouncementRepeated
        Announcements.ErrThird -> AnnouncementThird
        Announcements.ErrInvalid{} -> AnnouncementInvalid
        Announcements.ErrTooOld -> AnnouncementTooOld
  | Just (_ :: InFutureCheck.HeaderArrivalException) <- fromException e = Just AnnouncementInFuture
  | Just (exn :: ExnLeiosNotifyInvalidOffer) <- fromException e = Just $ case exn of
      ExnLeiosBlockOfferWithoutAnnouncement{} -> OfferWithoutAnnouncement
      ExnLeiosBlockOfferBadSize{} -> OfferBadSize
      ExnLeiosRepeatedBlockOffer{} -> OfferRepeated
      ExnLeiosClosureOfferWithoutAnnouncement{} -> ClosureOfferWithoutAnnouncement
      ExnLeiosRepeatedClosureOffer{} -> ClosureOfferRepeated
      ExnLeiosOfferTooOld{} -> OfferTooOld
      ExnLeiosBlockOfferOutsideHorizon{} -> OfferOutsideHorizon
  | Just (exn :: ExnLeiosNotifyInvalidVotes) <- fromException e = Just $ case exn of
      ExnLeiosVoteWithoutAnnouncement{} -> VoteWithoutAnnouncement
      ExnLeiosRepeatedVote{} -> VoteRepeated
      ExnLeiosVoteTooEarly{} -> VoteTooEarly
      ExnLeiosVoteTooLate{} -> VoteTooLate
      ExnLeiosVoteOutsideHorizon{} -> VoteOutsideHorizon
      ExnLeiosInvalidVote _ _ SeatNotResolvable -> VoteSeatNotResolvable
      ExnLeiosInvalidVote{} -> VoteInvalid
  | otherwise = Nothing

-- | Run a peer's server that answers each request with whatever @next@ yields
-- next, counting requests.
runReplyingServer ::
  LeiosNotifyCodec s ->
  StrictTVar (IOSim s) Int ->
  STM (IOSim s) (Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle) ->
  Channel (IOSim s) BSL.ByteString ->
  IOSim s ()
runReplyingServer c requests next chan = do
  peer <-
    leiosNotifyServerPeerLookahead
      (NotExcessiveRequests <$ atomically (modifyTVar requests (+ 1)))
      next
  fst
    <$> runLookaheadFixedSenderPeerWithLimits nullTracer c sizeLimits timeLimitsLeiosNotify chan peer

-- | The node's client, connected to a peer whose server answers with @next@;
-- the node demotes the peer once the peer has received @target@ requests.
runNodeClientAgainst ::
  NodeUnderTest (IOSim s) ->
  STM (IOSim s) (Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle) ->
  Int ->
  IOSim s NodeClientOutcome
runNodeClientAgainst node next target = do
  requests <- newTVarIO 0
  let envPeer =
        EnvPeer
          { epChainSyncServer = quietChainSyncServer
          , epLeiosNotifyServer = runReplyingServer (envLeiosNotifyCodec node) requests next
          , epLeiosNotifyClient = Nothing
          , -- Prompt Fetch assignment may request a synthetic offered body.
            -- Keep that unrelated protocol silent until fixture teardown:
            -- refusing it kills the peer mux before Notify can drain its ACKs.
            epLeiosFetchServer = silentLeiosFetchServer node
          , epLeiosFetchClient = Nothing
          }
  withNodeVsEnvConnection node (PeerAddr 1) envPeer $ \conn -> do
    client <- nodeLeiosNotifyClient conn
    early <-
      atomically $
        (Just <$> client)
          `orElse` (Nothing <$ (readTVar requests >>= check . (>= target)))
    result <- case early of
      Just result -> pure result
      Nothing -> do
        -- told to stop, the client drains its pipeline and ends
        connTerminate conn
        atomically client
    case result of
      Right _ -> NodeClientOutcome <$> readTVarIO requests
      Left e -> maybe (throwIO e) (pure . NodeClientDisconnected) (disconnectReason e)

-- | A peer that never has a notification: the node keeps exactly its
-- pipelining bound of requests outstanding.
nodeClientKeepsPipelineFull :: IOSim s NodeClientOutcome
nodeClientKeepsPipelineFull = withNode $ \node ->
  runNodeClientAgainst node retry leiosNotifyPipelineDepth

-- | Six replies, announcements from six elections, free six slots in the
-- pipeline, which the node fills again.
nodeClientRefillsPipeline :: IOSim s NodeClientOutcome
nodeClientRefillsPipeline = withNode $ \node -> do
  queue <- newTQueueIO
  atomically $
    mapM_ (writeTQueue queue) $
      [ MsgLeiosBlockAnnouncement $ ltbHeader $ setIssuer issuer $ ann 1 $ firstLeiosBlock 0
      | issuer <- [0 .. 5]
      ]
  runNodeClientAgainst node (readTQueue queue) (leiosNotifyPipelineDepth + 6)

nodeClientUnpromptedCancel :: IOSim s NodeClientOutcome
nodeClientUnpromptedCancel = withNode $ \node ->
  runNodeClientAgainst node (pure MsgCanceled) maxBound

-- | Announce an endorser block whose hash repeats the given byte 32 times.
ann :: Word8 -> LeiosTestBlock -> LeiosTestBlock
ann n = setAnnouncement (UnsafeHash (SBS.replicate 32 n)) 1000

-- | A peer that relays these headers, one per request.
nodeClientAgainstAnnouncements :: [LeiosTestBlock] -> IOSim s NodeClientOutcome
nodeClientAgainstAnnouncements blks = withNode $ \node -> do
  queue <- newTQueueIO
  atomically $ mapM_ (writeTQueue queue . MsgLeiosBlockAnnouncement . ltbHeader) blks
  runNodeClientAgainst node (readTQueue queue) (leiosNotifyPipelineDepth + length blks)

-- | The announcement arrives long after its slot: the peer connects only then.
nodeClientTooOld :: IOSim s NodeClientOutcome
nodeClientTooOld =
  withNode $
    nodeClientConnectingAt (realToFrac (maxAnnouncementAgeRecv defaultLeiosAnnouncementAgeLimits) + 100)

-- | The announcement arrives 39 s after its slot began, which only a receive
-- limit smaller than the default rejects.
nodeClientOlderThanConfigured :: IOSim s NodeClientOutcome
nodeClientOlderThanConfigured =
  withNodeAgeLimits limits $ nodeClientConnectingAt 40
 where
  limits = either (error . show) id $ mkLeiosAnnouncementAgeLimits 10 30

-- | The peer connects only at the given time, and relays the announcement of
-- 'firstLeiosBlock', whose slot begins at 1 s.
nodeClientConnectingAt :: DiffTime -> NodeUnderTest (IOSim s) -> IOSim s NodeClientOutcome
nodeClientConnectingAt at node = do
  threadDelay at
  queue <- newTQueueIO
  atomically $ writeTQueue queue $ MsgLeiosBlockAnnouncement $ ltbHeader $ ann 1 (firstLeiosBlock 0)
  runNodeClientAgainst node (readTQueue queue) (leiosNotifyPipelineDepth + 1)

-- | By the time the node connects, the current slot is past what its
-- immutable tip, still at genesis, can forecast to.
nodeClientGated :: IOSim s Int
nodeClientGated = withNodeForecastingOnly 5 $ \node -> do
  threadDelay 10
  requests <- newTVarIO 0
  let envPeer =
        EnvPeer
          { epChainSyncServer = quietChainSyncServer
          , epLeiosNotifyServer = runReplyingServer (envLeiosNotifyCodec node) requests retry
          , epLeiosNotifyClient = Nothing
          , epLeiosFetchServer = refusingLeiosFetchServer node
          , epLeiosFetchClient = Nothing
          }
  withNodeVsEnvConnection node (PeerAddr 1) envPeer $ \conn -> do
    threadDelay 10
    n <- readTVarIO requests
    connTerminate conn
    client <- nodeLeiosNotifyClient conn
    atomically client >>= either throwIO (\_ -> pure n)

-- | How many elections, body offers, closure offers and votes the client's state
-- holds once one of each is in, and once the immutable tip has passed them.
nodePrunesClientState :: IOSim s ((Int, Int, Int, Int), (Int, Int, Int, Int))
nodePrunesClientState =
  nodePrunesClientStateWith
    [MsgLeiosBlockOffer someOfferedPoint 1000, MsgLeiosBlockTxsOffer someOfferedPoint]
    advanceImmutableTip
    []

nodePrunesClientStateWith ::
  [Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle] ->
  (NodeUnderTest (IOSim s) -> IOSim s ()) ->
  [(DiffTime, Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle)] ->
  IOSim s ((Int, Int, Int, Int), (Int, Int, Int, Int))
nodePrunesClientStateWith offers prune extraReplies = withNodeCommittee committee 100000 $ \node -> do
  requests <- newTVarIO 0
  queue <- newTQueueIO
  let envPeer =
        EnvPeer
          { epChainSyncServer = quietChainSyncServer
          , epLeiosNotifyServer = runReplyingServer (envLeiosNotifyCodec node) requests (readTQueue queue)
          , epLeiosNotifyClient = Nothing
          , -- The node requests what the peer offers.
            epLeiosFetchServer = silentLeiosFetchServer node
          , epLeiosFetchClient = Nothing
          }
  withAsync
    ( feedAt queue $
        [(0, someAnnouncement)]
          ++ [(0, offer) | offer <- offers]
          -- within the vote's window
          ++ [(5, MsgLeiosVotes (NE.singleton (voteFor someAnnouncingBlock 0)))]
          ++ extraReplies
    )
    $ \_feeder ->
      withNodeVsEnvConnection node (PeerAddr 1) envPeer $ \_conn -> do
        atomically $ readTVar requests >>= check . (> leiosNotifyPipelineDepth + length offers + 1)
        beforePruning <- clientStateSize node
        prune node
        afterPruning <- clientStateSize node
        pure (beforePruning, afterPruning)

-- | Exercise the actual receive check at its deadline, then after forgetting
-- the seen seat. An older sampled receive time (or a backwards clock) must not
-- admit either that seat or a previously unseen seat after pruning.
voteDedupDeadline :: IOSim s Property
voteDedupDeadline = withNodeCommittee committee 100000 $ \node -> do
  immLedger <- atomically $ ChainDB.getImmutableLedger (nodeChainDB node)
  let vote = voteFor someAnnouncingBlock 0
      initial =
        emptyLeiosNotifyPeerState
          { lnpsAnnouncedRbHashes = Map.singleton (voteAnnouncingRbHash vote) (SlotNo 1)
          }
      judge at seat st =
        runExcept $
          checkLeiosVotes
            (nodeTopLevelConfig node)
            InFutureCheck.defaultClockSkew
            immLedger
            at
            (NE.singleton (voteFor someAnnouncingBlock seat))
            st
      outcome = either (disconnectReason . toException) (const Nothing)
  (seen, _) <- either throwIO pure $ judge (RelativeTime 5) 0 initial
  let deadline = lnsvReceiveUntil (lnpsVotes seen Map.! SlotNo 1)
      atDeadline = pruneLeiosNotifyPeerVotes deadline seen
      pastDeadline = addRelTime 0.001 deadline
      expired = pruneLeiosNotifyPeerVotes pastDeadline atDeadline
      oneSeat = insertLeiosSeat emptyLeiosSeatSet (LeiosSeatId 0)
      -- Receive deadlines need not increase with slot number when protocol
      -- parameters change, so pruning must inspect each slot's own deadline.
      varied =
        initial
          { lnpsVotes =
              Map.fromList
                [ (SlotNo 1, MkLeiosNotifySlotVotes pastDeadline oneSeat)
                , (SlotNo 2, MkLeiosNotifySlotVotes deadline oneSeat)
                ]
          }
  pure $
    conjoin
      [ counterexample "keeps records at the inclusive deadline" $
          lnpsVotes atDeadline === lnpsVotes seen
      , counterexample "drops records after the deadline" $
          lnpsVotes expired === Map.empty
      , counterexample "rejects a repeat at the deadline" $
          outcome (judge deadline 0 atDeadline) === Just VoteRepeated
      , counterexample "accepts an unseen seat at the deadline" $
          outcome (judge deadline 1 atDeadline) === Nothing
      , counterexample "rejects a forgotten repeat" $
          outcome (judge pastDeadline 0 expired) === Just VoteTooLate
      , counterexample "rejects an unseen late seat" $
          outcome (judge pastDeadline 1 expired) === Just VoteTooLate
      , counterexample "rejects an older sampled receive time" $
          outcome (judge (RelativeTime 5) 0 expired) === Just VoteTooLate
      , counterexample "keeps the pruning time monotone" $
          lnpsVotesPrunedAt (pruneLeiosNotifyPeerVotes deadline expired) === pastDeadline
      , counterexample "uses each slot's deadline" $
          Map.keys (lnpsVotes (pruneLeiosNotifyPeerVotes pastDeadline varied)) === [SlotNo 1]
      ]

-- | A quiet connected peer leaves announcements live while its
-- vote dedup records expire. No blocks are added, so the immutable tip stays
-- at genesis throughout.
nodePrunesVoteDedup :: IOSim s ((Int, Int, Int, Int), (Int, Int, Int, Int))
nodePrunesVoteDedup =
  -- Slot 1's voteUntil is 9 s; it can be received through 69 s, and the next
  -- periodic prune must have run by 71 s. The vote arrived at 5 s.
  nodePrunesClientStateWith [] (\_node -> threadDelay 66) []

-- | How many elections, body offers, closure offers and votes the node's
-- clients remember.
clientStateSize :: NodeUnderTest (IOSim s) -> IOSim s (Int, Int, Int, Int)
clientStateSize node = atomically $ do
  states <- IOLike.readTVar (getLeiosNotifyClientStates (nodeKernel node))
  sizes <- mapM (fmap size . IOLike.readTVar) (Map.elems states)
  pure
    ( sum [e | (e, _, _, _) <- sizes]
    , sum [b | (_, b, _, _) <- sizes]
    , sum [c | (_, _, c, _) <- sizes]
    , sum [v | (_, _, _, v) <- sizes]
    )
 where
  size st =
    ( Map.size (Announcements.live (lnpsAnnouncements st))
    , Set.size (lnpsBodyOffers st)
    , Set.size (lnpsClosureOffers st)
    , sum [sizeLeiosSeatSet (lnsvSeats votes) | votes <- Map.elems (lnpsVotes st)]
    )

-- | Put each reply in the queue at its time.
feedAt ::
  StrictTQueue (IOSim s) (Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle) ->
  [(DiffTime, Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle)] ->
  IOSim s ()
feedAt queue = go 0
 where
  go _now [] = pure ()
  go now ((at, msg) : rest) = do
    threadDelay (max 0 (at - now))
    atomically $ writeTQueue queue msg
    go (max now at) rest

-- | A peer that sends each reply at its time, the announcement of
-- 'someAnnouncingBlock' first.
nodeClientAgainstSchedule ::
  [(DiffTime, Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle)] ->
  IOSim s NodeClientOutcome
nodeClientAgainstSchedule schedule = withNodeCommittee committee 100000 $ \node -> do
  queue <- newTQueueIO
  let msgs = (0, someAnnouncement) : schedule
  withAsync (feedAt queue msgs) $ \_feeder ->
    runNodeClientAgainst node (readTQueue queue) (leiosNotifyPipelineDepth + length msgs)

-- | The first connection supplies a valid vote. The second has its own peer
-- state, so its first copy is @AlreadyKnown@ centrally, but its second must
-- still be rejected as a repeat from that peer.
nodeClientRepeatsKnownVote :: IOSim s (NodeClientOutcome, NodeClientOutcome)
nodeClientRepeatsKnownVote = withNodeCommittee committee 100000 $ \node -> do
  firstQueue <- newTQueueIO
  let vote :: Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle
      vote = MsgLeiosVotes (NE.fromList [voteFor someAnnouncingBlock 0])
  first <-
    withAsync (feedAt firstQueue [(0, someAnnouncement), (5, vote)]) $ \_feeder ->
      runNodeClientAgainst node (readTQueue firstQueue) (leiosNotifyPipelineDepth + 2)
  secondQueue <- newTQueueIO
  atomically $ mapM_ (writeTQueue secondQueue) [someAnnouncement, vote, vote]
  second <- runNodeClientAgainst node (readTQueue secondQueue) (leiosNotifyPipelineDepth + 3)
  pure (first, second)

-- | A vote from this seat for the announcement this block carries, signed with
-- the seat's key.
voteFor :: LeiosTestBlock -> Word16 -> LeiosVote
voteFor blk seat =
  MkLeiosVote
    rbHash
    (LeiosSeatId seat)
    (signDSIGN () rbHash (seatKeys !! fromIntegral seat))
 where
  rbHash = toRankingBlockHash (Proxy @LeiosTestBlock) (blockHash blk)

-- | One more seat than a votes message holds votes, each with a key.
seatKeys :: [LeiosSigningKey]
committee :: LeiosCommittee
(seatKeys, committee) = mkCommitteeFromTestSeats [(WithKey, 1 % 17) | _ <- [0 .. 16 :: Int]]

someAnnouncingBlock :: LeiosTestBlock
someAnnouncingBlock = ann 1 (firstLeiosBlock 0)

-- | Another announcement in the election of 'someAnnouncingBlock'.
equivocation :: LeiosTestBlock
equivocation = ann 2 (forkLeiosBlock (firstLeiosBlock 0))

-- | The peer records this announcement, but the node ignores it because its
-- operational-certificate counter is stale. Its votes bypass the central
-- signature and seat checks.
ignoredAnnouncingBlock :: LeiosTestBlock
ignoredAnnouncingBlock = setCounterBelowImmTips equivocation

-- | Make the first two slots immutable: k is 10, so twelve blocks do it.
advanceImmutableTip :: NodeUnderTest (IOSim s) -> IOSim s ()
advanceImmutableTip node = do
  threadDelay 20
  addBlocks node $
    take 12 $
      iterate successorLeiosBlock (firstLeiosBlock 1)
  threadDelay 1

-- | The peer sends this offer of an endorser block it announced, but only once
-- the immutable tip has passed it.
nodeClientOfferTooOld ::
  Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle -> IOSim s NodeClientOutcome
nodeClientOfferTooOld offer = withNode $ \node -> do
  queue <- newTQueueIO
  atomically $ writeTQueue queue someAnnouncement
  announced <- newEmptyTMVarIO
  let feed = do
        atomically $ readTMVar announced
        advanceImmutableTip node
        atomically $ writeTQueue queue offer
      next = do
        msg <- readTQueue queue
        _ <- tryPutTMVar announced ()
        pure msg
  withAsync feed $ \_feeder -> runNodeClientAgainst node next maxBound

-- | A peer that announces 'someOfferedPoint', then sends these.
nodeClientAgainstOffers ::
  [Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle] -> IOSim s NodeClientOutcome
nodeClientAgainstOffers msgs = withNode $ \node -> do
  queue <- newTQueueIO
  atomically $ mapM_ (writeTQueue queue) (someAnnouncement : msgs)
  runNodeClientAgainst node (readTQueue queue) (leiosNotifyPipelineDepth + 1 + length msgs)

someAnnouncement :: Message (LeiosNotify LeiosPoint (Header Blk) LeiosVote) StBusy StIdle
someAnnouncement = MsgLeiosBlockAnnouncement $ ltbHeader $ ann 1 (firstLeiosBlock 0)

-- | The endorser block 'someAnnouncement' announces.
someOfferedPoint :: LeiosPoint
someOfferedPoint = MkLeiosPoint (SlotNo 1) (UnsafeHash (SBS.replicate 32 1))

newtype NodeServerOutcome = NodeServerOutcome Int
  deriving (Eq, Show)

-- | The node never has a notification, so the peer's requests are all
-- outstanding when it quits.
nodeServerCancels :: IOSim s NodeServerOutcome
nodeServerCancels = withNode $ \node -> do
  requests <- newTVarIO 0
  replies <- newTVarIO 0
  stop <- newEmptyTMVarIO
  let codec' = envLeiosNotifyCodec node
      envPeer =
        EnvPeer
          { epChainSyncServer = quietChainSyncServer
          , epLeiosNotifyServer = runReplyingServer codec' requests retry
          , epLeiosNotifyClient = Just $ runPipelinedClient codec' replies 3 stop
          , epLeiosFetchServer = refusingLeiosFetchServer node
          , epLeiosFetchClient = Nothing
          }
  withNodeVsEnvConnection node (PeerAddr 1) envPeer $ \conn -> do
    threadDelay 10
    atomically $ putTMVar stop ()
    for_ (connPeerLeiosNotifyClient conn) $ \client -> atomically client >>= either throwIO pure
    server <- nodeLeiosNotifyServer conn
    atomically server >>= either throwIO pure
    NodeServerOutcome <$> readTVarIO replies

-- | A peer pipelining one request more than the node's server allows, so the
-- node disconnects it.
nodeServerExcessive :: IOSim s ExcessiveOutcome
nodeServerExcessive = withNode $ \node -> do
  requests <- newTVarIO 0
  replies <- newTVarIO 0
  stop <- newEmptyTMVarIO
  let codec' = envLeiosNotifyCodec node
      envPeer =
        EnvPeer
          { epChainSyncServer = quietChainSyncServer
          , epLeiosNotifyServer = runReplyingServer codec' requests retry
          , epLeiosNotifyClient =
              Just $ runPipelinedClient codec' replies (leiosNotifyPipelineDepth + 1) stop
          , epLeiosFetchServer = refusingLeiosFetchServer node
          , epLeiosFetchClient = Nothing
          }
  withNodeVsEnvConnection node (PeerAddr 1) envPeer $ \conn -> do
    server <- nodeLeiosNotifyServer conn
    atomically server >>= \case
      Left e | Just ExnLeiosNotifyExcessiveRequests <- fromException e -> pure $ ExcessiveOutcome Disconnected
      _ -> pure $ ExcessiveOutcome NotDisconnected

-- | Whether the node's initiator bundle, and its initiator-and-responder bundle,
-- include LeiosNotify among their hot mini-protocols for this version.
nodeRunsLeiosNotify :: NodeToNodeVersion -> IOSim s (Bool, Bool)
nodeRunsLeiosNotify ntnVersion = withNode $ \node ->
  pure
    ( runsLeiosNotify $
        NTN.initiator mempty defaultMiniProtocolParameters ntnVersion versionData (nodeApps node ())
    , runsLeiosNotify $
        NTN.initiatorAndResponder
          mempty
          defaultMiniProtocolParameters
          ntnVersion
          versionData
          (nodeApps node ())
    )
 where
  versionData = nodeVersionData ntnVersion
  runsLeiosNotify bundle = case withHot bundle of
    WithHot protocols -> leiosNotifyMiniProtocolNum `elem` map miniProtocolNum protocols

-- | The node's default mini-protocol parameters, with the tx-submission logic
-- the Leios testnet runs.
defaultMiniProtocolParameters :: MiniProtocolParameters
defaultMiniProtocolParameters =
  mkDefaultMiniProtocolParameters TxSubmissionLogicV1 defaultNodeTxSubmissionConfig
