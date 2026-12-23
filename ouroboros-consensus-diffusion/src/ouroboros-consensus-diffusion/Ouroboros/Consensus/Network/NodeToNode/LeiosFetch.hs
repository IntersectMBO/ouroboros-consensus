{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The node's LeiosFetch client and server, and what the node-to-node wiring
-- needs to run them.
module Ouroboros.Consensus.Network.NodeToNode.LeiosFetch
  ( leiosFetchClient
  , runLeiosFetchClient
  , leiosFetchMiniProtocol
  , leiosFetchServer
  , catchAndRethrow
  ) where

import Cardano.Network.NodeToNode (addSafetyMargin)
import Cardano.Network.PeerSelection (PeerTrustable)
import qualified Control.Concurrent.Class.MonadSTM.Strict as S
import Control.DeepSeq (NFData)
import Control.Monad.Class.MonadTimer.SI (MonadTimer)
import Control.Tracer (Tracer, mkTracer, traceWith)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (toList)
import qualified Data.IntSet.NonEmpty as NEIntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Strict as V
import Network.Mux.Timeout (withTimeoutSerial)
import Network.TypedProtocol.Codec (AnyMessage (..), Codec)
import Network.TypedProtocol.Driver (runPipelinedPeerWithDriver)
import Ouroboros.Consensus.Leios.Types
  ( EndorserBlock
  , LeiosPoint (..)
  , LeiosTx (..)
  , Serialised (..)
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client
  ( LeiosFetchClientPeerPipelined
  , leiosFetchClientPeerPipelined
  , toLeiosFetchClientPeerPipelined
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies
  ( LeiosFetchClientContext
  , awaitTerminate
  , emitContextObservations
  , nextLeiosFetchJob
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel
  ( LeiosFetchKernel (..)
  , LeiosPeerLifetimeId
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Server
  ( ExnLeiosInvalidRequest (..)
  , LeiosFetchRequestHandler (..)
  , LeiosFetchServerPeer
  , leiosFetchServerPeer
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace (TraceLeiosFetchServerEvent (..))
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type
  ( LeiosFetch
  , Message (..)
  , TxsBitmap
  , timeLimitsLeiosFetch
  , txsBitmapToTxIndices
  )
import Ouroboros.Consensus.Network.LeiosFetch
  ( leiosFetchMiniProtocolNum
  , leiosFetchPipelineDepth
  , maxLeiosFetchIngressBytes
  )
import Ouroboros.Consensus.Storage.LeiosDB.API (LeiosDbReader (..))
import Ouroboros.Consensus.Util.IOLike
  ( Exception
  , IOLike
  , MonadCatch (..)
  , MonadThrow (..)
  , atomically
  , getMonotonicTime
  , onException
  )
import Ouroboros.Network.Channel (Channel)
import Ouroboros.Network.ControlMessage (ControlMessageSTM)
import Ouroboros.Network.Driver.Limits
  ( DriverObservation (..)
  , ProtocolSizeLimits (..)
  , TraceSendRecv
  , driverWithLimitsAndObservations
  )
import Ouroboros.Network.Mux
  ( DirectionalLimits (..)
  , MiniProtocol (..)
  , MiniProtocolLimits (..)
  , MiniProtocolWithExpandedCtx
  , RunMiniProtocolWithExpandedCtx
  , StartOnDemandOrEagerly (..)
  )

-- | The node's LeiosFetch client, which sends the requests the node's
-- decision loop assigns to the peer, and ends when the node demotes the peer.
leiosFetchClient ::
  (IOLike m, Ord peer) =>
  LeiosFetchKernel m peer blk ->
  ControlMessageSTM m ->
  R.Client m (LeiosPeerLifetimeId peer) ->
  LeiosFetchClientPeerPipelined LeiosPoint (Serialised EndorserBlock) LeiosTx m ()
leiosFetchClient kernel controlMessageSTM client =
  toLeiosFetchClientPeerPipelined $
    leiosFetchClientPeerPipelined
      leiosFetchPipelineDepth
      (awaitTerminate client controlMessageSTM)
      (nextLeiosFetchJob (lfkContext kernel) client)

-- | Use the ordinary codec and driver limits. The observer distinguishes
-- waiting on the channel from local decoding, including input left over
-- from the preceding reply. The typed receiver settles replies in order.
runLeiosFetchClient ::
  forall m peer failure bytes.
  (IOLike m, MonadTimer m, Ord peer, NFData failure, Show failure) =>
  Tracer m (TraceSendRecv (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)) ->
  Codec (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx) failure m bytes ->
  ProtocolSizeLimits (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx) bytes ->
  LeiosFetchClientContext m peer ->
  R.Client m peer ->
  LeiosFetchClientPeerPipelined LeiosPoint (Serialised EndorserBlock) LeiosTx m () ->
  Channel m bytes ->
  m ((), Maybe bytes)
runLeiosFetchClient tracer codec sizes ctx client peer channel = do
  -- A chunk can contain the end of one reply and all of the next.
  -- Remember the read time until the decoder consumes its last byte.
  lastChunk <- atomically (S.newTVar Nothing)
  let emit = emitContextObservations ctx
      close failed = atomically (A.invocationClosed client failed) >>= emit
      sent = do
        at <- getMonotonicTime
        atomically (A.observeSend client at) >>= emit
      observer ::
        Tracer m (DriverObservation (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx) bytes)
      observer = mkTracer $ \case
        RecvStarting{} -> atomically $ R.decoding client True
        RecvAwaiting -> atomically $ R.decoding client False
        RecvChunk chunk -> do
          at <- getMonotonicTime
          atomically $ do
            R.decoding client True
            if dataSize sizes chunk > 0 then S.writeTVar lastChunk (Just at) else pure ()
        RecvComplete trailing -> do
          now <- getMonotonicTime
          let buffered = maybe False ((> 0) . dataSize sizes) trailing
          events <- atomically $ do
            lastRead <- S.readTVar lastChunk
            if buffered then pure () else S.writeTVar lastChunk Nothing
            A.completeWire client buffered (maybe now id lastRead) now
          emit events
        RecvFailed{} -> pure () -- The registration bracket releases the FIFO.
        SendReturned (AnyMessage msg) -> case msg of
          MsgLeiosBlockRequest{} -> sent
          MsgLeiosBlockTxsRequest{} -> sent
          _ -> pure ()
      action = withTimeoutSerial $ \timeoutFn ->
        let driver =
              driverWithLimitsAndObservations tracer observer timeoutFn codec sizes timeLimitsLeiosFetch channel
         in runPipelinedPeerWithDriver driver peer
  result <- action `onException` close True
  close False
  pure result

-- | The node's LeiosFetch server, which serves endorser blocks and their
-- transactions from the LeiosDB, through the connection's own reader.
leiosFetchServer ::
  MonadCatch m =>
  Tracer m TraceLeiosFetchServerEvent ->
  LeiosDbReader m ->
  LeiosFetchServerPeer LeiosPoint (Serialised EndorserBlock) LeiosTx m ()
leiosFetchServer tracer reader =
  leiosFetchServerPeer $ MkLeiosFetchRequestHandler $ \case
    MsgLeiosBlockRequest point ->
      fmap MsgLeiosBlock $
        catchAndRethrow tracer TraceLeiosFetchServerInvalidRequest $
          catchAndRethrow tracer (TraceLeiosFetchServerBlockDbFailure point) $
            serveEb tracer reader point
    MsgLeiosBlockTxsRequest point txsBitmap ->
      fmap MsgLeiosBlockTxs $
        catchAndRethrow tracer TraceLeiosFetchServerInvalidRequest $
          catchAndRethrow tracer (TraceLeiosFetchServerTxsDbFailure point txsBitmap) $
            serveTxs tracer reader point txsBitmap

serveEb ::
  MonadThrow m =>
  Tracer m TraceLeiosFetchServerEvent ->
  LeiosDbReader m ->
  LeiosPoint ->
  m (Serialised EndorserBlock)
serveEb tracer reader point = do
  -- TODO Disconnect a client that requests what the node never offered it.
  traceWith tracer $ TraceLeiosFetchServerBlockRequested point
  lookupEbBody reader point >>= \case
    Nothing -> throwIO $ ExnLeiosUnknownBlockRequested point
    -- The bytes as they arrived, sent without decoding them.
    Just eb -> do
      traceWith tracer $
        TraceLeiosFetchServerBlockServed point (fromIntegral (BSL.length (unSerialised eb)))
      pure eb

serveTxs ::
  MonadThrow m =>
  Tracer m TraceLeiosFetchServerEvent ->
  LeiosDbReader m ->
  LeiosPoint ->
  TxsBitmap ->
  m (V.Vector LeiosTx)
serveTxs tracer reader point txsBitmap = do
  -- TODO Disconnect a client that requests what the node never offered it.
  traceWith tracer $ TraceLeiosFetchServerTxsRequested point (length offsets)
  -- The bytes of each requested offset the node holds.
  held <- batchRetrieveTxs reader point (Set.fromList offsets)
  if Map.size held == length offsets
    then do
      let txs = map MkLeiosTx (Map.elems held)
          n = length txs
      traceWith tracer $
        TraceLeiosFetchServerTxsServed point n (sum [BS.length (leiosTxBytes tx) | tx <- txs])
      pure $ V.fromListN n txs
    else throwIO $ ExnLeiosUnknownTxsRequested point (filter (`Map.notMember` held) offsets)
 where
  -- Ascending, which is the order the reply must be in.
  offsets = toList (NEIntSet.toAscList (txsBitmapToTxIndices txsBitmap))

-- | Trace an exception of the event's type that the action throws, then
-- rethrow it.
catchAndRethrow :: (MonadCatch m, Exception e) => Tracer m ev -> (e -> ev) -> m a -> m a
catchAndRethrow tracer mkEvent action =
  action `catch` \e -> do
    traceWith tracer (mkEvent e)
    throwIO e

-- | LeiosFetch as a node-to-node mini-protocol.
leiosFetchMiniProtocol ::
  RunMiniProtocolWithExpandedCtx mode addr PeerTrustable b m a c ->
  MiniProtocolWithExpandedCtx mode addr PeerTrustable b m a c
leiosFetchMiniProtocol run =
  MiniProtocol
    { miniProtocolNum = leiosFetchMiniProtocolNum
    , miniProtocolStart = StartOnDemand
    , miniProtocolLimits = leiosFetchProtocolLimits
    , miniProtocolRun = run
    }

-- | The initiator's existing allowance bounds all outstanding replies.
-- Startup checks the configured credit against it including CBOR framing.
leiosFetchProtocolLimits :: DirectionalLimits
leiosFetchProtocolLimits =
  DirectionalLimits
    { initiatorLimits =
        MiniProtocolLimits
          { maximumIngressQueue = addSafetyMargin maxLeiosFetchIngressBytes
          }
    , responderLimits =
        MiniProtocolLimits
          { -- An honest peer pipelines at most 'leiosFetchPipelineDepth' (150)
            -- requests. The 600 kB EB ceiling gives at most 17,142 txs
            -- (@maxTxsPerEndorserBlock@), hence 268 bitmap chunks of at most
            -- 12 CBOR bytes each. With the point, envelope and mux header,
            -- each request fits in 3.3 kB: about 0.5 MB for the pipeline.
            -- Allow roughly twice that, rounded to 1 MB.
            maximumIngressQueue = 1000 * 1000
          }
    }
