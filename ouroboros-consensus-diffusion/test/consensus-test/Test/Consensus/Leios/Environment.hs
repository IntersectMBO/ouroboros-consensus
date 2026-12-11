{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TupleSections #-}

-- | The node's peers, as run by the Leios node-vs-environment tests.
--
-- A peer connects to the node as the node's diffusion layer would have it: over
-- an in-memory bearer, the two run the handshake and then a mux each. The
-- node's end runs its whole negotiated bundle, starting every initiator as for
-- a hot peer and every responder as the bundle says. The peer's end answers
-- each of the node's initiators:
--
-- - KeepAlive and PeerSharing with the servers a node runs;
-- - BlockFetch and TxSubmission by never saying anything, which is all the node
--   sees of a peer with nothing to offer;
-- - ChainSync, LeiosNotify and LeiosFetch with whatever the test gives it.
module Test.Consensus.Leios.Environment
  ( ChainSyncStep (..)
  , EnvChain
  , EnvPeer (..)
  , LeiosFetchCodec
  , LeiosNotifyCodec
  , NodeVsEnvConnection (..)
  , chainSyncServerOf
  , envLeiosFetchCodec
  , envLeiosNotifyCodec
  , newEnvChain
  , quietChainSyncServer
  , refusingLeiosFetchServer
  , scriptedChainSyncServer
  , serveChain
  , silentLeiosFetchServer
  , withNodeVsEnvConnection
  ) where

import Cardano.Network.NodeToNode
  ( blockFetchMiniProtocolNum
  , chainSyncMiniProtocolNum
  , keepAliveMiniProtocolNum
  , nodeToNodeHandshakeCodec
  , nodeToNodeVersionDataCodec
  , peerSharingMiniProtocolNum
  )
import Cardano.Network.NodeToNode.Version (NodeToNodeVersion, NodeToNodeVersionData)
import Cardano.Network.PeerSelection.PeerTrustable (PeerTrustable (..))
import Codec.CBOR.Read (DeserialiseFailure)
import qualified Control.Concurrent.Class.MonadSTM as LazySTM
import qualified Control.Concurrent.Class.MonadSTM.Strict as Strict
import Control.Monad (void, when)
import Control.Monad.Class.MonadTimer.SI (registerDelay)
import Control.Monad.IOSim (IOSim)
import Control.Tracer (nullTracer)
import Data.ByteString.Lazy (ByteString)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Traversable (for)
import qualified Network.Mux as Mx
import Network.Mux.Bearer.Queues (QueueChannel (..), queueChannelAsBearer)
import Network.TypedProtocol.Codec (Codec)
import Numeric.Natural (Natural)
import Ouroboros.Consensus.Block
  ( Header
  , Point
  , blockNo
  , blockSlot
  , getHeader
  , headerHash
  , pattern BlockPoint
  , pattern GenesisPoint
  )
import Ouroboros.Consensus.Config (configCodec)
import Ouroboros.Consensus.Leios.Types (EndorserBlock, LeiosPoint, LeiosTx, LeiosVote, Serialised)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Server
  ( LeiosFetchRequestHandler (..)
  , leiosFetchServerPeer
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type (LeiosFetch)
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Type (LeiosNotify)
import Ouroboros.Consensus.Network.LeiosFetch (leiosFetchMiniProtocolNum)
import Ouroboros.Consensus.Network.LeiosNotify (leiosNotifyMiniProtocolNum)
import qualified Ouroboros.Consensus.Network.NodeToNode as NTN
import Ouroboros.Consensus.Node.ExitPolicy (NodeToNodeInitiatorResult)
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.Block (Tip (..))
import Ouroboros.Network.Channel (Channel)
import Ouroboros.Network.ConnectionId (ConnectionId (..))
import Ouroboros.Network.ConnectionManager.Types (DataFlow (..), Provenance (..))
import Ouroboros.Network.Context
  ( ExpandedInitiatorContext (..)
  , ResponderContext (..)
  )
import Ouroboros.Network.ControlMessage (ControlMessage (..))
import Ouroboros.Network.Diffusion.Policies (deactivateTimeout)
import Ouroboros.Network.Driver.Simple (runPeer)
import Ouroboros.Network.KeepAlive (keepAliveServer)
import Ouroboros.Network.Mock.Chain (ChainUpdate (..))
import qualified Ouroboros.Network.Mock.Chain as Chain
import Ouroboros.Network.Mock.ProducerState
  ( ChainProducerState (..)
  , findFirstPoint
  , followerInstruction
  , initChainProducerState
  , initFollower
  , switchFork
  , updateFollower
  )
import Ouroboros.Network.Mux
  ( MiniProtocol (..)
  , MiniProtocolCb (..)
  , OuroborosApplication (..)
  , RunMiniProtocol (..)
  , TemperatureBundle (..)
  , fromOuroborosBundle
  , mkMiniProtocolInfos
  , withoutProtocolTemperature
  )
import Ouroboros.Network.PeerSelection.Governor.Types (makePublicPeerSelectionStateVar)
import Ouroboros.Network.PeerSelection.LedgerPeers.Type (IsBigLedgerPeer (..))
import Ouroboros.Network.PeerSharing
  ( PeerSharingAPI
  , newPeerSharingAPI
  , peerSharingServer
  , ps_POLICY_PEER_SHARE_MAX_PEERS
  , ps_POLICY_PEER_SHARE_STICKY_TIME
  )
import Ouroboros.Network.Protocol.ChainSync.Server
  ( ChainSyncServer (..)
  , ServerStIdle (..)
  , ServerStIntersect (..)
  , ServerStNext (..)
  , chainSyncServerPeer
  )
import Ouroboros.Network.Protocol.Handshake
  ( HandshakeArguments (..)
  , HandshakeResult (..)
  , Versions
  , acceptableVersion
  , combineVersions
  , queryVersion
  , runHandshakeClient
  , runHandshakeServer
  , simpleSingletonVersions
  , timeLimitsHandshake
  )
import Ouroboros.Network.Protocol.KeepAlive.Server (keepAliveServerPeer)
import Ouroboros.Network.Protocol.PeerSharing.Server (peerSharingServerPeer)
import System.Random (StdGen)
import Test.Consensus.Leios.NodeUnderTest

type LeiosNotifyCodec s =
  Codec (LeiosNotify LeiosPoint (Header Blk) LeiosVote) DeserialiseFailure (IOSim s) ByteString

type LeiosFetchCodec s =
  Codec
    (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)
    DeserialiseFailure
    (IOSim s)
    ByteString

-- | What a peer runs for the Leios mini-protocols.
data EnvPeer m = EnvPeer
  { epChainSyncServer :: STM m () -> ChainSyncServer (Header Blk) (Point Blk) (Tip Blk) m ()
  -- ^ Answers the node's ChainSync client. Given what returns once
  -- 'connTerminate' has told the node to wind down, as each server here uses it
  -- to answer a request it would otherwise leave pending forever: a real peer
  -- keeps sending headers, so the node's client sees the request to terminate
  -- and ends rather than being killed.
  , epLeiosNotifyServer :: Channel m ByteString -> m ()
  -- ^ Answers the node's client.
  , epLeiosNotifyClient :: Maybe (Channel m ByteString -> m ())
  -- ^ Talks to the node's server, if the test has the peer do so.
  , epLeiosFetchServer :: Channel m ByteString -> m ()
  -- ^ Answers the node's LeiosFetch client.
  , epLeiosFetchClient :: Maybe (Channel m ByteString -> m ())
  -- ^ Talks to the node's LeiosFetch server, if the test has the peer do so.
  }

-- | A connection from the node to a peer, once the handshake has settled on a
-- version.
data NodeVsEnvConnection m = NodeVsEnvConnection
  { connTerminate :: m ()
  -- ^ Tell the node's initiators to wind down, in the order the node demotes a
  -- peer to cold: the hot ones, then the established ones once ChainSync and
  -- BlockFetch have ended (or the node's 'deactivateTimeout' has passed). The
  -- end of KeepAlive makes the node kill a ChainSync client still running, so
  -- telling them all at once would kill it, which fails the connection.
  , connNodeInitiators ::
      Map Mx.MiniProtocolNum (STM m (Either SomeException NodeToNodeInitiatorResult))
  -- ^ The result of each of the node's initiators.
  , connNodeResponders :: Map Mx.MiniProtocolNum (STM m (Either SomeException ()))
  -- ^ The result of each of the node's responders.
  , connPeerLeiosNotifyClient :: Maybe (STM m (Either SomeException ()))
  -- ^ The result of the peer's LeiosNotify client, if it runs one.
  , connPeerLeiosFetchClient :: Maybe (STM m (Either SomeException ()))
  -- ^ The result of the peer's LeiosFetch client, if it runs one.
  }

-- | Connect the node to the peer at the given address, run the body, then shut
-- both ends down.
withNodeVsEnvConnection ::
  NodeUnderTest (IOSim s) ->
  PeerAddr ->
  EnvPeer (IOSim s) ->
  (NodeVsEnvConnection (IOSim s) -> IOSim s a) ->
  IOSim s a
withNodeVsEnvConnection node addr envPeer body = withOnlyConnection node addr $ do
  nodeToPeer <- Strict.newTBQueueIO bearerQueueCapacity
  peerToNode <- Strict.newTBQueueIO bearerQueueCapacity
  let nodeBearer = queueChannelAsBearer sduSize QueueChannel{readQueue = peerToNode, writeQueue = nodeToPeer}
      peerBearer = queueChannelAsBearer sduSize QueueChannel{readQueue = nodeToPeer, writeQueue = peerToNode}
      nodeConnId = ConnectionId{localAddress = nodeAddr, remoteAddress = addr}
      peerConnId = ConnectionId{localAddress = addr, remoteAddress = nodeAddr}
  (bundle, version) <-
    concurrently
      (runHandshakeClient nodeBearer nodeConnId handshakeArguments (nodeVersions node))
      (runHandshakeServer peerBearer peerConnId handshakeArguments peerVersions)
      >>= \case
        (Right (HandshakeNegotiationResult bundle version _), Right HandshakeNegotiationResult{}) ->
          pure (bundle, version)
        _ -> throwIO $ userError "the node and the peer did not agree on a version"
  hotControl <- Strict.newTVarIO Continue
  establishedControl <- Strict.newTVarIO Continue
  peerSharingAPI <- do
    publicPeerSelectionStateVar <- makePublicPeerSelectionStateVar
    newPeerSharingAPI
      publicPeerSelectionStateVar
      (seedEnvPeerSharing (nodeSeeds node))
      ps_POLICY_PEER_SHARE_STICKY_TIME
      ps_POLICY_PEER_SHARE_MAX_PEERS
  let terminating = Strict.readTVar hotControl >>= check . (== Terminate)
      protocols = getOuroborosApplication (fromOuroborosBundle bundle)
      hot = Set.fromList $ map miniProtocolNum $ withoutProtocolTemperature $ withHot bundle
      controlOf num
        | Set.member num hot = Strict.readTVar hotControl
        | otherwise = Strict.readTVar establishedControl
      infos = mkMiniProtocolInfos (\_ _ -> Nothing) Outbound Duplex bundle
      codecs = envCodecs node version
  nodeMux <- Mx.new Mx.nullTracers Nothing infos
  peerMux <- Mx.new Mx.nullTracers Nothing infos
  withAsync (Mx.run nodeMux nodeBearer) $ \_ ->
    withAsync (Mx.run peerMux peerBearer) $ \_ -> do
      for_ protocols $ \MiniProtocol{miniProtocolNum} ->
        Mx.runMiniProtocol
          peerMux
          miniProtocolNum
          Mx.ResponderDirection
          (peerResponder codecs peerSharingAPI envPeer terminating miniProtocolNum)
      connPeerLeiosNotifyClient <-
        for (epLeiosNotifyClient envPeer) $ \client ->
          Mx.runMiniProtocol
            peerMux
            leiosNotifyMiniProtocolNum
            Mx.InitiatorDirection
            (fmap (,Nothing) . client)
      connPeerLeiosFetchClient <-
        for (epLeiosFetchClient envPeer) $ \client ->
          Mx.runMiniProtocol
            peerMux
            leiosFetchMiniProtocolNum
            Mx.InitiatorDirection
            (fmap (,Nothing) . client)
      nodeProtocols <-
        for protocols $ \MiniProtocol{miniProtocolNum, miniProtocolRun} ->
          case miniProtocolRun of
            InitiatorAndResponderProtocol initiator responder -> do
              initiatorResult <-
                Mx.runMiniProtocol
                  nodeMux
                  miniProtocolNum
                  Mx.InitiatorDirection
                  ( runMiniProtocolCb
                      initiator
                      ExpandedInitiatorContext
                        { eicConnectionId = nodeConnId
                        , eicControlMessage = controlOf miniProtocolNum
                        , eicIsBigLedgerPeer = IsBigLedgerPeer
                        , eicExtraFlags = IsNotTrustable
                        }
                  )
              responderResult <-
                Mx.runMiniProtocol
                  nodeMux
                  miniProtocolNum
                  Mx.ResponderDirection
                  (runMiniProtocolCb responder ResponderContext{rcConnectionId = nodeConnId})
              pure ((miniProtocolNum, initiatorResult), (miniProtocolNum, responderResult))
      result <-
        body
          NodeVsEnvConnection
            { connTerminate = do
                atomically $ Strict.writeTVar hotControl Terminate
                deadline <- registerDelay deactivateTimeout
                atomically $
                  sequence_
                    [ void result
                    | ((num, result), _) <- nodeProtocols
                    , num `elem` [chainSyncMiniProtocolNum, blockFetchMiniProtocolNum]
                    ]
                    `orElse` (LazySTM.readTVar deadline >>= check)
                atomically $ Strict.writeTVar establishedControl Terminate
            , connNodeInitiators = Map.fromList (map fst nodeProtocols)
            , connNodeResponders = Map.fromList (map snd nodeProtocols)
            , connPeerLeiosNotifyClient
            , connPeerLeiosFetchClient
            }
      Mx.stop nodeMux
      Mx.stop peerMux
      pure result

-- | Run the action as the node's only connection to the peer at the given
-- address, as the diffusion layer would: two connections with the same
-- 'ConnectionId' never run mini-protocols at the same time (see
-- "Ouroboros.Network.ConnectionId#exclusivity"), and the node relies on that.
withOnlyConnection :: NodeUnderTest (IOSim s) -> PeerAddr -> IOSim s a -> IOSim s a
withOnlyConnection node addr = bracket_ connect disconnect
 where
  connect = atomically $ do
    connected <- readTVar (nodeConnectedPeers node)
    when (Set.member addr connected) $
      throwSTM $
        userError $
          "the node connects to " <> show addr <> " while still connected to it"
    writeTVar (nodeConnectedPeers node) (Set.insert addr connected)
  disconnect = atomically $ modifyTVar (nodeConnectedPeers node) (Set.delete addr)

-- | The node's own address.
nodeAddr :: PeerAddr
nodeAddr = PeerAddr 0

-- | How many SDUs each direction of the bearer holds. When it is full, the
-- sending mux waits, as it would on a full socket buffer, so any size works.
bearerQueueCapacity :: Natural
bearerQueueCapacity = 10

-- | The SDU size of the socket bearer a node uses.
sduSize :: Mx.SDUSize
sduSize = Mx.SDUSize 12288

-- | What a node uses for the handshake, without its tracers.
handshakeArguments ::
  HandshakeArguments (ConnectionId PeerAddr) NodeToNodeVersion NodeToNodeVersionData (IOSim s)
handshakeArguments =
  HandshakeArguments
    { haHandshakeTracer = nullTracer
    , haBearerTracer = nullTracer
    , haHandshakeCodec = nodeToNodeHandshakeCodec
    , haVersionDataCodec = nodeToNodeVersionDataCodec
    , haAcceptVersion = acceptableVersion
    , haQueryVersion = queryVersion
    , haTimeLimits = timeLimitsHandshake
    }

-- | The peer offers every version, with the version data the node itself
-- offers.
peerVersions :: Versions NodeToNodeVersion NodeToNodeVersionData ()
peerVersions =
  combineVersions
    [ simpleSingletonVersions version (nodeVersionData version) (const ())
    | version <- [minBound .. maxBound]
    ]

-- | The peer's answer to the node's initiator with the given number.
peerResponder ::
  NodeCodecs s ->
  PeerSharingAPI PeerAddr StdGen (IOSim s) ->
  EnvPeer (IOSim s) ->
  -- | returns once the node has been told to wind the connection down
  STM (IOSim s) () ->
  Mx.MiniProtocolNum ->
  Channel (IOSim s) ByteString ->
  IOSim s ((), Maybe ByteString)
peerResponder codecs peerSharingAPI envPeer terminating num chan
  | num == chainSyncMiniProtocolNum =
      runPeer
        nullTracer
        (NTN.cChainSyncCodec codecs)
        chan
        (chainSyncServerPeer (epChainSyncServer envPeer terminating))
  | num == keepAliveMiniProtocolNum =
      runPeer nullTracer (NTN.cKeepAliveCodec codecs) chan (keepAliveServerPeer keepAliveServer)
  | num == peerSharingMiniProtocolNum =
      runPeer
        nullTracer
        (NTN.cPeerSharingCodec codecs)
        chan
        (peerSharingServerPeer (peerSharingServer peerSharingAPI))
  | num == leiosNotifyMiniProtocolNum =
      (,Nothing) <$> epLeiosNotifyServer envPeer chan
  | num == leiosFetchMiniProtocolNum =
      (,Nothing) <$> epLeiosFetchServer envPeer chan
  | otherwise =
      atomically retry

-- | A ChainSync server whose chain is empty and never grows.
--
-- The node gives a peer that is not trustable a random 135 to 269 seconds to
-- send its next header, and then disconnects, so a test that keeps a
-- connection open longer than 135 seconds loses it. That is probably not what
-- such a test intends, so it should serve a chain that grows instead.
quietChainSyncServer ::
  STM (IOSim s) () -> ChainSyncServer (Header Blk) (Point Blk) (Tip Blk) (IOSim s) ()
quietChainSyncServer = scriptedChainSyncServer []

-- | What 'scriptedChainSyncServer' answers a request for the next update with.
data ChainSyncStep
  = -- | The header, which it reports as its tip.
    SendRollForward (Header Blk)
  | SendRollBackward (Point Blk) (Tip Blk)

-- | A ChainSync server that finds the intersection at genesis, answers each
-- request for the next update with the next step, and then answers no more,
-- but once: when the node is told to wind the connection down, with a roll
-- back to the point the client already holds, which changes nothing.
scriptedChainSyncServer ::
  [ChainSyncStep] ->
  STM (IOSim s) () ->
  ChainSyncServer (Header Blk) (Point Blk) (Tip Blk) (IOSim s) ()
scriptedChainSyncServer steps0 terminating = go GenesisPoint TipGenesis True steps0
 where
  -- the point the client holds and the tip told with it, and whether the
  -- request at termination is still to be answered
  go point tip pending steps =
    ChainSyncServer $
      pure $
        ServerStIdle
          { recvMsgRequestNext = pure $ case steps of
              []
                | pending ->
                    Right $ do
                      atomically terminating
                      pure $ SendMsgRollBackward point tip (go point tip False [])
                | otherwise -> Right $ atomically retry
              SendRollForward hdr : rest ->
                let tip' = Tip (blockSlot hdr) (headerHash hdr) (blockNo hdr)
                 in Left $
                      SendMsgRollForward
                        hdr
                        tip'
                        (go (BlockPoint (blockSlot hdr) (headerHash hdr)) tip' pending rest)
              SendRollBackward point' tip' : rest ->
                Left $ SendMsgRollBackward point' tip' (go point' tip' pending rest)
          , recvMsgFindIntersect = \points ->
              pure $
                if any isGenesis points
                  then SendMsgIntersectFound GenesisPoint TipGenesis (go GenesisPoint TipGenesis pending steps)
                  else SendMsgIntersectNotFound TipGenesis (go point tip pending steps)
          , recvMsgDoneClient = pure ()
          }
  isGenesis = \case
    GenesisPoint -> True
    BlockPoint{} -> False

-- | A chain a peer serves over ChainSync, which the test can change while the
-- peer serves it.
newtype EnvChain m = EnvChain (Strict.StrictTVar m (ChainProducerState Blk))

-- | A chain of these blocks, oldest first.
newEnvChain :: [Blk] -> IOSim s (EnvChain (IOSim s))
newEnvChain blks =
  EnvChain <$> Strict.newTVarIO (initChainProducerState (Chain.fromOldestFirst blks))

-- | Serve these blocks instead, oldest first. If they do not extend the old
-- chain, the peer rolls the node back, as a real peer would.
serveChain :: EnvChain (IOSim s) -> [Blk] -> IOSim s ()
serveChain (EnvChain var) blks =
  atomically $ Strict.modifyTVar var $ switchFork (Chain.fromOldestFirst blks)

-- | A ChainSync server of the chain, which says nothing once the node holds
-- all of it, until the chain changes, but once: when the node is told to wind
-- the connection down, with a roll back to the chain's head, which the client
-- already holds.
--
-- A real peer would say that it has no more headers for now, and ChainSync
-- jumping stops relying on a peer that says so. But the node gives the peer
-- only 10 seconds to say something, so a test must change the chain within
-- that time to keep the connection.
chainSyncServerOf ::
  EnvChain (IOSim s) ->
  STM (IOSim s) () ->
  ChainSyncServer (Header Blk) (Point Blk) (Tip Blk) (IOSim s) ()
chainSyncServerOf (EnvChain var) terminating = ChainSyncServer $ (\r -> idle r True) <$> newFollower
 where
  newFollower = atomically $ do
    (cps, r) <- initFollower GenesisPoint <$> Strict.readTVar var
    Strict.writeTVar var cps
    pure r

  -- whether the request at termination is still to be answered
  idle r pending =
    ServerStIdle
      { recvMsgRequestNext = Left <$> atomically (nextUpdate r pending)
      , recvMsgFindIntersect = \points -> atomically $ do
          cps <- Strict.readTVar var
          case findFirstPoint points cps of
            Nothing -> pure $ SendMsgIntersectNotFound (tipOf cps) (next r pending)
            Just point -> do
              let cps' = updateFollower r point cps
              Strict.writeTVar var cps'
              pure $ SendMsgIntersectFound point (tipOf cps') (next r pending)
      , recvMsgDoneClient = pure ()
      }

  next r pending = ChainSyncServer $ pure $ idle r pending

  nextUpdate r pending = do
    cps <- Strict.readTVar var
    case followerInstruction r cps of
      Nothing
        | pending -> do
            -- with no instruction the follower is at the chain's head
            terminating
            pure $ SendMsgRollBackward (Chain.headPoint (chainState cps)) (tipOf cps) (next r False)
        | otherwise -> retry
      Just (update, cps') -> do
        Strict.writeTVar var cps'
        pure $ case update of
          AddBlock blk -> SendMsgRollForward (getHeader blk) (tipOf cps') (next r pending)
          RollBack point -> SendMsgRollBackward point (tipOf cps') (next r pending)

  tipOf = Chain.headTip . chainState

-- | The node's codecs, at every mini-protocol's bytes.
type NodeCodecs s =
  NTN.Codecs
    Blk
    PeerAddr
    DeserialiseFailure
    (IOSim s)
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString
    ByteString

envCodecs :: NodeUnderTest (IOSim s) -> NodeToNodeVersion -> NodeCodecs s
envCodecs node =
  NTN.defaultCodecs
    (configCodec (nodeTopLevelConfig node))
    ()
    (const encodePeerAddr)
    (const decodePeerAddr)

envLeiosNotifyCodec :: NodeUnderTest (IOSim s) -> LeiosNotifyCodec s
envLeiosNotifyCodec node = NTN.cLeiosNotifyCodec (envCodecs node maxBound)

envLeiosFetchCodec :: NodeUnderTest (IOSim s) -> LeiosFetchCodec s
envLeiosFetchCodec node = NTN.cLeiosFetchCodec (envCodecs node maxBound)

-- | A LeiosFetch server that never replies, as a peer that offers what it then
-- does not serve.
silentLeiosFetchServer :: NodeUnderTest (IOSim s) -> Channel (IOSim s) ByteString -> IOSim s ()
silentLeiosFetchServer node chan =
  fst <$> runPeer nullTracer (envLeiosFetchCodec node) chan (leiosFetchServerPeer silent)
 where
  silent = MkLeiosFetchRequestHandler $ \_request -> atomically retry

-- | A LeiosFetch server that disconnects a client that sends any request.
refusingLeiosFetchServer :: NodeUnderTest (IOSim s) -> Channel (IOSim s) ByteString -> IOSim s ()
refusingLeiosFetchServer node chan =
  fst <$> runPeer nullTracer (envLeiosFetchCodec node) chan (leiosFetchServerPeer refuse)
 where
  refuse = MkLeiosFetchRequestHandler $ \_request ->
    throwIO $ userError "the environment's LeiosFetch server serves nothing"
