{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Exercise the real pipelined client, codec, driver observations and reply
-- handlers with a simulated channel and clock.
module Test.Consensus.Leios.LeiosFetch.Wire (tests) where

import qualified Codec.CBOR.Read as CBOR
import Control.Monad (unless, void, when)
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.Monad.IOSim (IOSim, runSimOrThrow)
import Control.Tracer (mkTracer, nullTracer)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import qualified Data.Vector.Strict as V
import Data.Word (Word32)
import qualified Network.TypedProtocol.Codec as Codec
import Ouroboros.Consensus.Leios.Types
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type
import Ouroboros.Consensus.Network.NodeToNode.LeiosFetch (runLeiosFetchClient)
import Ouroboros.Consensus.Storage.LeiosDB.API (LeiosDbWriter (..))
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.Channel (Channel (..))
import Ouroboros.Network.ControlMessage (ControlMessage (..), ControlMessageSTM)
import Ouroboros.Network.Driver.Limits (ProtocolLimitFailure (..))
import Test.Consensus.Leios.LeiosFetch.Replies (fixture, fixtureElection, newContext)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Util.Orphans.IOLike ()

type NetworkCodec m =
  Codec.Codec
    (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)
    CBOR.DeserialiseFailure
    m
    BL.ByteString

codec :: MonadST m => NetworkCodec m
codec =
  codecLeiosFetch
    20000
    encodeLeiosPoint
    decodeLeiosPoint
    encodeSerialisedEndorserBlock
    decodeSerialisedEndorserBlock
    encodeLeiosTx
    decodeLeiosTx

tests :: TestTree
tests =
  testGroup
    "wire"
    [ testCase "a silent source still hits the driver's hard time limit" $
        runSimOrThrow silent @?= (True, Time 60)
    , testCase "a client draining its pipeline cannot strand an outstanding job" $
        let (p, _, _) = fixture in runSimOrThrow demote @?= [L.Job p 0]
    , testCase "a complete reply waiting for our decoder never earns a stall" $
        runSimOrThrow (decodePause True) @?= (False, False)
    , testCase "waiting for the rest of an incomplete reply restores the original deadline" $
        runSimOrThrow (decodePause False) @?= (False, True)
    , testCase "an obsolete body is skipped before dispatch and returns its reservation" $
        runSimOrThrow obsolete @?= [(FetchObsoleteSkipped, 0)]
    , testCase "a full TX write queue protects both the job and its follower" $
        runSimOrThrow (blockedWriter Silent) @?= (True, Nothing, Just (Time 10.5))
    , testCase "consume a trailing body from the same read after the TX write" $
        runSimOrThrow (blockedWriter Buffered) @?= (True, Nothing, Nothing)
    , testCase "disconnect during a blocked TX enqueue allows a new copy" $
        runSimOrThrow (blockedWriter Disconnect) @?= (True, Nothing, Nothing)
    ]

type Context s = LeiosFetchClientContext (IOSim s) Int
type Client s = R.Client (IOSim s) Int

open :: Context s -> Int -> IOSim s (Client s)
open ctx peer = atomically (R.openClient (lfcRuntime ctx) peer False (pure Nothing))

body :: LeiosPoint -> LeiosBlockRequest
body point =
  let (_, eb, _) = fixture in MkLeiosBlockRequest point (encodeEndorserBlockSize eb) maxBound

queue :: Client s -> LeiosFetchRequest -> IOSim s ()
queue client req = do
  result <- atomically $ R.enqueueRequest client (Time 0) req
  either (fail . show) (const (pure ())) result

runClient ::
  NetworkCodec (IOSim s) -> Context s -> Client s -> Channel (IOSim s) BL.ByteString -> IOSim s ()
runClient = runClientWith (pure Continue)

runClientWith ::
  ControlMessageSTM (IOSim s) ->
  NetworkCodec (IOSim s) ->
  Context s ->
  Client s ->
  Channel (IOSim s) BL.ByteString ->
  IOSim s ()
runClientWith control active ctx client channel =
  void $
    runLeiosFetchClient
      nullTracer
      active
      (byteLimitsLeiosFetch (fromIntegral . BL.length))
      ctx
      client
      ( toLeiosFetchClientPeerPipelined $
          leiosFetchClientPeerPipelined 150 (awaitTerminate client control) (nextLeiosFetchJob ctx client)
      )
      channel

-- Exercise the real dispatch hook. Reading the job pool in the tracer
-- also checks that the scheduler has released its lock before reporting.
obsolete :: IOSim s [(FetchPhase, Word32)]
obsolete = do
  (base, _) <- newContext
  let (p, eb, _) = fixture
  client <- open base 0
  queue client (LeiosBlockRequest (body p))
  processLeiosBlock base 1 (body p) (serialiseEndorserBlock eb)
  events <- uncheckedNewTVarM []
  let observe event = do
        _ <- readMVar (lfcOutstanding base)
        atomically $ modifyTVar events (event :)
      ctx = base{lfcDetailTracer = mkTracer observe}
  MkSomeLeiosFetchJob actions _ _ <- atomically $ nextLeiosFetchJob ctx client
  sent <- beforeDispatch actions
  when sent (fail "sent an obsolete request")
  details <- readTVarIO events
  pure
    [ (phase, fetchBodies usage)
    | TraceLeiosFetchDetailEvent _ _ (FetchTransition _ phase _ usage) <- details
    ]

-- The governor can ask a hot client to stop long before its final
-- response arrives. Replies during draining are ignored. Have a second
-- peer offer the same closure before any of the protocols unregister.
demote :: IOSim s [L.Work LeiosPoint]
demote = do
  (ctx, _) <- newContext
  let (p, eb, _) = fixture
      offer = PeerOffers Map.empty (Map.singleton p (Time 0))
      plan peers =
        modifyMVar_ (lfcOutstanding ctx) $
          assignRequests
            (lfcRuntime ctx)
            (Time 0)
            (const (Right maxBound))
            Nothing
            (Map.fromList [(peer, offer) | peer <- peers])
  processLeiosBlock ctx 0 (body p) (serialiseEndorserBlock eb)
  a <- open ctx 0
  b <- open ctx 1
  plan [0]
  sent <- uncheckedNewTVarM False
  stopping <- uncheckedNewTVarM False
  let channel = Channel{send = \_ -> atomically $ writeTVar sent True, recv = atomically retry}
      control = do
        readTVar sent >>= check
        writeTVar stopping True
        pure Terminate
  withAsync (runClientWith control codec ctx a channel) $ \worker -> do
    link worker
    atomically $ readTVar stopping >>= check
    plan [0, 1]
    cmds <- atomically $ flushTQueue (R.clientQueue b)
    pure (map (R.workOf . R.commandRequest) cmds)

silent :: IOSim s (Bool, Time)
silent = do
  (ctx, _) <- newContext
  client <- open ctx 0
  let (point, _, _) = fixture
  queue client (LeiosBlockRequest (body point))
  outcome <- try (runClient codec ctx client Channel{send = const (pure ()), recv = atomically retry})
  now <- getMonotonicTime
  let timedOut = case outcome of Left (ExceededTimeLimit _) -> True; _ -> False
  pure (timedOut, now)

decodePause :: forall s. Bool -> IOSim s (Bool, Bool)
decodePause completeInput = do
  (ctx, _) <- newContext
  client <- open ctx 0
  let rt = lfcRuntime ctx
      (point, eb, _) = fixture
  queue client (LeiosBlockRequest (body point))
  used <- uncheckedNewTVarM False
  let base :: NetworkCodec (IOSim s)
      base = codec
      encoded = Codec.encode base (MsgLeiosBlock (serialiseEndorserBlock eb))
      payload = if completeInput then encoded else BL.take 2 encoded
      channel =
        Channel
          { send = const (pure ())
          , recv = do
              atomically $ readTVar used >>= check . not
              SI.threadDelay 0.1
              atomically (writeTVar used True)
              pure (Just payload)
          }
      slow = base{Codec.decode = \tok -> pause <$> Codec.decode base tok}
      pause ::
        Codec.DecodeStep BL.ByteString failure (IOSim s) a ->
        Codec.DecodeStep BL.ByteString failure (IOSim s) a
      pause (Codec.DecodePartial k) = Codec.DecodePartial $ \bytes -> SI.threadDelay 2 >> k bytes
      pause step = step
      stalled = do
        now <- getMonotonicTime
        st <- readTVarIO (R.runtimeFacts rt)
        pure $ R.blocked (R.sessions (R.expireHeads now (const True) st) Map.! 0)
  withAsync (runClient slow ctx client channel) $ \worker -> do
    link worker
    SI.threadDelay 1.1
    during <- stalled
    SI.threadDelay 1.1
    after <- stalled
    pure (during, after)

data Follower = Silent | Buffered | Disconnect
  deriving Eq

-- | Send two requests. The server answers the TX request and may include
-- the next body in the same read. Block before the DB accepts the TXs.
-- A 10 s local pause is much longer than either soft allowance.
blockedWriter :: forall s. Follower -> IOSim s (Bool, Maybe Time, Maybe Time)
blockedWriter follower = do
  (base, _) <- newContext
  let (p, eb, txs) = fixture
      q = p{pointSlotNo = 6}
      rt = lfcRuntime base
      outstanding = lfcOutstanding base
  processLeiosBlock base 0 (body p) (serialiseEndorserBlock eb)
  a <- open base 0
  b <- open base 1
  let offer = PeerOffers Map.empty (Map.singleton p (Time 0))
  modifyMVar_ outstanding $
    assignRequests
      rt
      (Time 0)
      (const (Right maxBound))
      Nothing
      (Map.singleton 0 offer)
  modifyMVar_ outstanding $
    pure
      . focusElectionIfUnfocused (fixtureElection q) (pointEbHash q)
      . recordReferencedPoint q SNothing
  queue a (LeiosBlockRequest (body q))
  sent <- uncheckedNewTVarM (0 :: Int)
  used <- uncheckedNewTVarM False
  writing <- uncheckedNewTVarM False
  release <- uncheckedNewTVarM False
  events <- uncheckedNewTVarM []
  let writer = lfcWriter base
      ctx =
        base
          { lfcDetailTracer = mkTracer $ atomically . modifyTVar events . (:)
          , lfcWriter =
              writer
                { writeTxs = \pt fills -> do
                    atomically $ writeTVar writing True
                    atomically $ readTVar release >>= check
                    writeTxs writer pt fills
                }
          }
      baseCodec :: NetworkCodec (IOSim s)
      baseCodec = codec
      encoded =
        Codec.encode baseCodec (MsgLeiosBlockTxs (V.fromList txs))
          <> if follower == Buffered
            then Codec.encode baseCodec (MsgLeiosBlock (serialiseEndorserBlock eb))
            else BL.empty
      channel =
        Channel
          { send = \_ -> atomically $ modifyTVar sent (+ 1)
          , recv = atomically $ do
              readTVar sent >>= check . (== 2)
              readTVar used >>= check . not
              writeTVar used True
              pure (Just encoded)
          }
      snapshot = readTVarIO (R.runtimeFacts rt)
      job = L.Job p 0
  withAsync (runClient baseCodec ctx a channel) $ \worker -> do
    link worker
    atomically $ readTVar writing >>= check
    SI.threadDelay 10
    during <- R.expireHeads (Time 10) (const True) <$> snapshot
    let protected = not (R.workEligible job during) && not (R.blocked (R.sessions during Map.! 0))
    if follower == Disconnect
      then do
        cancel worker
        modifyMVar_ outstanding $ \out -> do
          atomically $ R.closePeer rt 0
          pure (removePeerFromOutstanding 0 out)
        modifyMVar_ outstanding $
          assignRequests
            rt
            (Time 10)
            (const (Right maxBound))
            Nothing
            (Map.singleton 1 offer)
        new <- atomically $ flushTQueue (R.clientQueue b)
        unless (map (R.workOf . R.commandRequest) new == [job]) (fail "no retry after disconnect")
      else do
        atomically $ writeTVar release True
        SI.threadDelay 0.1
        out <- readMVar outstanding
        when (workStillNeeded job out) (fail "TX write failed to settle")
        when (follower == Buffered && workStillNeeded (L.Body q) out) (fail "buffered body was lost")
        when (follower == Buffered) $ do
          details <- reverse <$> readTVarIO events
          let times phase =
                [ (fetchOrdinal req, at)
                | TraceLeiosFetchDetailEvent 0 _ (FetchTransition req actual at _) <- details
                , actual == phase
                ]
          unless (times FetchReplyReceived == [(0, Time 0), (1, Time 0)]) $
            fail "the trailing body lost its channel-read time"
          unless (times FetchHandlerStarted == [(0, Time 0), (1, Time 10)]) $
            fail "the second handler should start after the blocked write"
          let settled = [(0, Time 10), (1, Time 10)]
          unless (all ((== settled) . times) [FetchWriterAccepted, FetchReceiptSettled, FetchResourceSettled]) $
            fail "wrong write, settlement or credit release time"
    after <- R.nextDeadline <$> snapshot
    pure (protected, R.nextDeadline during, after)
