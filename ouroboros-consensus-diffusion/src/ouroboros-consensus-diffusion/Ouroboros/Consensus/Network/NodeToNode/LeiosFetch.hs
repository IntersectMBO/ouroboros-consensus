{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The node's LeiosFetch client and server, and what the node-to-node wiring
-- needs to run them.
module Ouroboros.Consensus.Network.NodeToNode.LeiosFetch
  ( runLeiosFetchClient
  , leiosFetchClient
  , leiosFetchMiniProtocol
  , leiosFetchServer
  , catchAndRethrow
  ) where

import Cardano.Network.NodeToNode (addSafetyMargin)
import Cardano.Network.PeerSelection (PeerTrustable)
import Control.DeepSeq (NFData)
import Control.Monad.Class.MonadTimer.SI (MonadTimer)
import Control.Tracer (Tracer, traceWith)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import qualified Data.IntSet.NonEmpty as NEIntSet
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Vector.Strict as V
import Network.Mux.Timeout (withTimeoutSerial)
import Network.TypedProtocol.Codec (Annotator (..), AnyMessage (..), Codec, hoistAnnotation)
import Network.TypedProtocol.Driver (runPipelinedPeerWithDriver)
import Ouroboros.Consensus.Leios.Types
  ( EndorserBlock
  , LeiosPoint (..)
  , LeiosTx (..)
  , Serialised (..)
  , maxEndorserBlockBytesSize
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
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Server
  ( ExnLeiosInvalidRequest (..)
  , LeiosFetchRequestHandler (..)
  , LeiosFetchServerPeer
  , leiosFetchServerPeer
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
  ( FetchPhase (..)
  , FetchRoutine (..)
  , TraceLeiosFetchServerEvent (..)
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type
  ( LeiosFetch (..)
  , Message (..)
  , SingLeiosFetch
  , TxsBitmap
  , leiosBlockMessageOverhead
  , maxLeiosTxsResponseBytesSize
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
  , readTVar
  )
import Ouroboros.Network.Channel (Channel)
import Ouroboros.Network.ControlMessage (ControlMessageSTM)
import Ouroboros.Network.Driver.Limits (ProtocolSizeLimits, TraceSendRecv)
import Ouroboros.Network.Driver.Progress
  ( MessageReceipt (receiptObservedAt)
  , ProgressLimits (..)
  , ReceiveScope (..)
  , progressDriverWithLimits
  , progressTrailingBytes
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
      (awaitTerminate controlMessageSTM)
      (nextLeiosFetchJob (lfkContext kernel) client)

-- | The ordinary legacy-codec client with connection-bound FIFO observations.
-- Complete-message original arrival times survive decoder and handler delays;
-- no incremental payload salvage or cancellation is added to the protocol.
runLeiosFetchClient ::
  forall m peer failure.
  (IOLike m, MonadTimer m, Ord peer, NFData failure, Show failure) =>
  Tracer m (TraceSendRecv (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)) ->
  Codec (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx) failure m BL.ByteString ->
  ProtocolSizeLimits (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx) BL.ByteString ->
  LeiosFetchClientContext m peer ->
  R.Client m peer ->
  LeiosFetchClientPeerPipelined LeiosPoint (Serialised EndorserBlock) LeiosTx m () ->
  Channel m BL.ByteString ->
  m ((), Maybe BL.ByteString)
runLeiosFetchClient tracer codec sizes ctx client peer channel = do
  result <- action `onException` close True
  close False
  pure result
 where
  rt = R.clientRuntime client
  source = R.clientPeer client
  close failed = do
    events <- atomically $ do
      before <- readTVar (R.runtimeFacts rt)
      let captured = case Map.lookup source (R.sessions before) of
            Just session
              | R.invocation session == R.clientInvocation client ->
                  [ A.Routine
                      (L.AttemptKey source (R.clientInvocation client) 0)
                      (FetchInvocationClosed (A.usageSummary rt source before) failed)
                  ]
            _ -> []
      R.closeClient client
      pure captured
    let !captured = A.forceObservations events
    emitContextObservations ctx captured
  action = withTimeoutSerial $ \timeoutFn -> do
    let scope ::
          forall (st :: LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx).
          SingLeiosFetch st -> m (ReceiveScope m ())
        scope _ = do
          (key, attempt) <- atomically (R.receiverAttempt client)
          let bound = case R.attemptWork attempt of
                L.Body{} -> maxEndorserBlockBytesSize + leiosBlockMessageOverhead
                L.Job{} -> maxLeiosTxsResponseBytesSize
              req = R.attemptRequest attempt
          pure
            ReceiveScope
              { receiveLimits = ProgressLimits bound 0 0
              , -- Retained input is local work too. Defer peer expiry until the
                -- decoder either establishes the terminal receipt or needs more
                -- channel input. This changes no absolute deadline or allowance.
                receiveStarted = atomically (R.publishInput client True)
              , receiveInputStarting = atomically (R.publishInput client True)
              , receiveInput = \_ -> pure ()
              , receiveAwaitInput = atomically (R.publishInput client False)
              , receiveProgress = \_ -> throwIO R.MissingAttempt
              , receiveComplete = \receipt _ -> do
                  handlingAt <- getMonotonicTime
                  events <- atomically $ do
                    let arrivedAt = receiptObservedAt receipt
                    R.completeWire client key arrivedAt
                    received <- A.transition rt key req FetchReplyReceived arrivedAt
                    handling <- A.transition rt key req FetchHandlerStarted handlingAt
                    pure [received, handling]
                  emitContextObservations ctx events
              , receiveAbort = \_ -> atomically (R.publishInput client False)
              }
        observe (AnyMessage msg) at = case msg of
          MsgLeiosBlockRequest{} -> sent at
          MsgLeiosBlockTxsRequest{} -> sent at
          _ -> pure ()
        sent at = do
          events <- atomically $ do
            before <- readTVar (R.runtimeFacts rt)
            R.observeSend client at
            following <- readTVar (R.runtimeFacts rt)
            event <- case Map.lookup source (R.sessions before) of
              Just session
                | key Seq.:<| _ <- R.sendQueue session
                , Just attempt <- Map.lookup key (R.attempts before) ->
                    Just <$> A.transition rt key (R.attemptRequest attempt) FetchSendReturned at
              _ -> pure Nothing
            pure
              ( [value | Just value <- [event]]
                  ++ A.headChanges (A.headSummary source before) (A.headSummary source following)
              )
          -- Detach the immutable snapshots immediately after commit, before
          -- a delayed tracer can retain their runtime maps. Keep this pure
          -- work outside STM so a retry does not repeat it.
          let !captured = A.forceObservations events
          emitContextObservations ctx captured
        -- This policy consumes complete replies through the ordinary codec.
        -- Ignore the general driver's element emitter; the annotator conversion
        -- ignores its extra input bytes and does not add per-TX prefix salvage.
        driver =
          progressDriverWithLimits
            tracer
            timeoutFn
            (const (hoistAnnotation (Annotator . const) codec))
            sizes
            (BL.take . fromIntegral)
            timeLimitsLeiosFetch
            (fromIntegral maxLeiosFetchIngressBytes)
            scope
            observe
            channel
    ((), trailing) <- runPipelinedPeerWithDriver driver peer
    pure ((), progressTrailingBytes trailing)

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
        TraceLeiosFetchServerBlockServed point (fromIntegral (BL.length (unSerialised eb)))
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

-- | The initiator's ingress queue must hold every reply the client may have
-- requested and not yet consumed: 'maxLeiosFetchIngressBytes' of payload.
-- The margin covers the framing around those bytes (see
-- 'Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type.byteLimitsLeiosFetch').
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
