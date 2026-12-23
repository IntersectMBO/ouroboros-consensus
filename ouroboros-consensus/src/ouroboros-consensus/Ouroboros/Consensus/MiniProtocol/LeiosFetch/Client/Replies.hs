{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | What the node's LeiosFetch clients do: send the requests the decision
-- logic assigned to their peer, and take in the replies.
--
-- Taking in a reply is where the node acquires an endorser block or its
-- transactions, so it is also where it emits each acquisition, once the write
-- is durable: 'AcquiredEb' when the body is, and 'AcquiredEbTxs' when no job of
-- its closure remains. An endorser block the node forged is acquired here too,
-- as one that arrived with no peer ('acquireForgedEb').
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies
  ( LeiosFetchClientContext (..)
  , ExnLeiosFetchInvalidReply (..)
  , ExnLeiosFetchRequestInvariantViolated (..)
  , JobMismatch (..)
  , awaitTerminate
  , nextLeiosFetchJob
  , emitContextObservations
  , processLeiosBlock
  , newBodyQueue
  , processLeiosBlockTxs
  , acquireForgedEb
  , noMempoolTxsAndVersion0
  ) where

import Cardano.Ledger.Binary (DecoderError)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Control.Monad (forever, unless, when)
import Control.Monad.Except (runExcept)
import Control.Tracer (Tracer, traceWith)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (for_, toList)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.IntSet.NonEmpty as NEIntSet
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time.Clock (NominalDiffTime)
import qualified Data.Vector.Strict as V
import Data.Void (Void)
import Data.Word (Word32, Word64)
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( RelativeTime
  , SystemTime (..)
  , diffRelTime
  )
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16)
import Ouroboros.Consensus.Leios.Acquisitions (LeiosAcquisition (..))
import Ouroboros.Consensus.Leios.TxCache.API
  ( LandedTx (..)
  , LeiosTxCache (..)
  , TxState (..)
  , insertBody
  )
import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , ElectionId (..)
  , EndorserBlock
  , EndorserBlockHash
  , ForgedEndorserBlock (..)
  , LeiosEbByteSizes (..)
  , LeiosMempoolTxs (..)
  , LeiosPoint (..)
  , LeiosTx (..)
  , Serialised (..)
  , TxHash
  , TxOffset
  , deserialiseEndorserBlock
  , encodeEndorserBlockSize
  , endorserBlockHash
  , endorserBlockReferences
  , hashLeiosTx
  , hashSerialisedEndorserBlock
  , leiosEbByteSizes
  , maxTxsPerEndorserBlock
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client
  ( LeiosFetchJobActions (..)
  , SomeLeiosFetchJob (..)
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Coverage as Coverage
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
  ( EbFetchState (..)
  , EbState (..)
  , LeiosBlockRequest (..)
  , LeiosBlockTxsRequest (..)
  , LeiosFetchRequest (..)
  , LeiosOutstanding (..)
  , acquireEbBody
  , completeTxRequest
  , ebStateOnset
  , holdForgedEb
  , newLeiosJobPool
  , unpickTxRequest
  , workStillNeeded
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
  ( FetchArrivalBytes
  , FetchPhase (..)
  , FetchRoutine (..)
  , LeiosBlockTxSources (..)
  , LeiosTxCacheInsertBodySummary
  , TraceLeiosFetchClientEvent (..)
  , TraceLeiosFetchDetailEvent
  , fetchArrivalEvicted
  , fetchArrivalExtra
  , fetchArrivalGood
  , fetchArrivalInvalid
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type (Message (..), txsBitmapFromTxIndices)
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Storage.LeiosDB.API
  ( LeiosDbWriter (..)
  , LocalFills
  , Promise (..)
  )
import Ouroboros.Consensus.Util.IOLike
  ( Exception
  , IOLike
  , STM
  , StrictMVar
  , atomically
  , bracket
  , evaluate
  , finally
  , getMonotonicTime
  , modifyMVarMasked
  , modifyMVar_
  , newTBQueueIO
  , readMVar
  , readTBQueue
  , retry
  , throwIO
  , throwSTM
  , withMVar
  , writeTBQueue
  )
import Ouroboros.Consensus.Util.SparseBitmap (SparseBitmapError)
import Ouroboros.Network.ControlMessage (ControlMessage (..), ControlMessageSTM)

-- | What every LeiosFetch client of the node shares.
data LeiosFetchClientContext m peer = MkLeiosFetchClientContext
  { lfcRuntime :: !(R.Runtime m peer)
  , lfcOutstanding :: !(StrictMVar m (LeiosOutstanding peer))
  , lfcSubmitBody :: !(LeiosPoint -> m () -> m Bool)
  -- ^ Submit a validated body. False if another copy is already being processed.
  , lfcTxCache :: !(LeiosTxCache m () VersionWord16)
  -- ^ Records each validated tx with the major protocol version it was
  -- validated under. The Mempool and LeiosVoting validate a tx only under the
  -- current major version, so a recorded validation still holds exactly when
  -- its version matches the current one.
  , lfcWriter :: !(LeiosDbWriter m)
  , lfcNotify :: !(LeiosAcquisition -> STM m ())
  -- ^ Emit an acquisition to the rest of the node.
  --
  -- Called with asynchronous exceptions masked while holding 'lfcOutstanding',
  -- so this action must not block. If it ever uses a bounded queue, for
  -- example, revisit these under-lock uses: blocking STM remains interruptible
  -- even while masked.
  , lfcSystemTime :: !(SystemTime m)
  -- ^ For reporting slot-relative ages at intake, before local storage work.
  , lfcMempoolTxs :: !(Set TxHash -> m (LeiosMempoolTxs ByteString))
  -- ^ For the subset of these txs the node's Mempool currently holds, their
  -- bytes; and the major protocol version the Mempool validated them all under.
  , lfcDetailTracer :: !(Tracer m (TraceLeiosFetchDetailEvent peer))
  -- ^ Per-request events can be disabled independently.
  , lfcTracer :: !(Tracer m (TraceLeiosFetchClientEvent peer))
  }

emitContextObservations :: Monad m => LeiosFetchClientContext m peer -> [A.Observation peer] -> m ()
emitContextObservations ctx = A.emitObservations (lfcTracer ctx) (lfcDetailTracer ctx)

-- The body worker can finish after its peer has left. Capture the original
-- request identity rather than looking up the peer again.
data WriteTrace m = WriteTrace
  { writerAccepted :: Maybe BytesSize -> m ()
  , receiptSettled :: m ()
  }

noWriteTrace :: Applicative m => WriteTrace m
noWriteTrace = WriteTrace (const (pure ())) (pure ())

-- | A reply an honest peer would not send; the ensuing thread death
-- disconnects it.
data ExnLeiosFetchInvalidReply
  = -- | The endorser block does not have the requested hash.
    ExnLeiosBlockWrongHash
      !LeiosPoint
      -- | the hash of what arrived
      !EndorserBlockHash
  | -- | The endorser block has the requested hash, but not the size the peer
    -- offered it at.
    ExnLeiosBlockWrongSize
      !LeiosPoint
      -- | the offered size
      !BytesSize
      -- | its actual size
      !BytesSize
  | -- | The endorser block has the requested hash, but does not decode, so no
    -- honest peer holds it.
    ExnLeiosBlockUndecodable !LeiosPoint !DecoderError
  | -- | The endorser block is larger than the ledger allows.
    ExnLeiosBlockTooBig
      !LeiosPoint
      -- | its size
      !BytesSize
      -- | the most the ledger allows
      !BytesSize
  | -- | The endorser block references more transaction bytes than the ledger
    -- allows.
    ExnLeiosClosureTooBig
      !LeiosPoint
      -- | the bytes it references
      !Word64
      -- | the most the ledger allows
      !Word64
  | -- | The referenced transaction definitely fails its slot's maxTxSize
    -- check: even allowing for serialization overhead, the bytes the ledger
    -- checks must exceed maxTxSize. The exact check remains with the ledger.
    ExnLeiosTxDefinitelyTooBig
      !LeiosPoint
      -- | the largest referenced transaction
      !Word64
      -- | the slot's maxTxSize multiplied by 1.01, rounded down
      !Word64
  | -- | Not as many transactions arrived as were requested.
    ExnLeiosBlockTxsWrongCount
      !LeiosPoint
      -- | how many were requested
      !Int
      -- | how many arrived
      !Int
  | -- | The transactions that arrived for a job are not the ones its
    -- endorser block lists.
    ExnLeiosBlockTxsJobMismatch !LeiosPoint !Jobs.LeiosJobId !JobMismatch
  deriving Show

instance Exception ExnLeiosFetchInvalidReply

-- | How a job's transactions differ from what it covers.
data JobMismatch = JobBytesSizeMismatch | JobCommitmentMismatch
  deriving Show

-- | A node-local invariant of its own outgoing request was violated: never
-- expected, since a job's offsets are always non-empty and within the
-- bitmap's width by construction.
data ExnLeiosFetchRequestInvariantViolated
  = -- | The request's jobs named no offsets at all.
    ExnLeiosBlockTxsRequestEmpty !LeiosPoint
  | -- | The request's offsets could not be named by a 'TxsBitmap'.
    ExnLeiosBlockTxsRequestBitmap !LeiosPoint !SparseBitmapError
  deriving Show

instance Exception ExnLeiosFetchRequestInvariantViolated

-----

-- | Withdraw the client as soon as it switches to draining. The client
-- ignores subsequent replies, so other peers can take the work now.
-- See 'R.closeClient' for the remaining picks.
awaitTerminate :: (IOLike m, Ord peer) => R.Client m peer -> ControlMessageSTM m -> STM m ()
awaitTerminate client controlMessageSTM =
  controlMessageSTM >>= \case
    Terminate -> () <$ R.closeClient client
    -- Only warm mini-protocols receive this, and LeiosFetch is hot.
    Quiesce -> retry
    Continue -> retry

-- | The next request the decision logic assigned to this peer, with what to do
-- with its reply. Blocks until there is one.
nextLeiosFetchJob ::
  forall peer m.
  (Ord peer, IOLike m) =>
  LeiosFetchClientContext m peer ->
  R.Client m peer ->
  STM m (SomeLeiosFetchJob LeiosPoint (Serialised EndorserBlock) LeiosTx m)
nextLeiosFetchJob ctx client = do
  command <- R.takeRequest client
  let req = R.commandRequest command
      rt = lfcRuntime ctx
      key = R.commandKey command
      emit = emitContextObservations ctx
      traceWrite phase bodySize = do
        now <- getMonotonicTime
        event <- atomically (A.transition rt key req phase now)
        emit
          (event : [A.Routine key (FetchBodyWon (A.requestSummaryOf key req) size) | Just size <- [bodySize]])
      writes = WriteTrace (traceWrite FetchWriterAccepted) (traceWrite FetchReceiptSettled Nothing)
      actions =
        LeiosFetchJobActions
          { beforeDispatch = do
              (dispatch, event) <- modifyMVarMasked (lfcOutstanding ctx) $ \out -> do
                let wanted = workStillNeeded (R.workOf req) out
                now <- getMonotonicTime
                result@(send, _) <- atomically $ do
                  send <- R.commitRequest client command wanted
                  let phase = if send then FetchDispatchCommitted else FetchObsoleteSkipped
                  event <- A.transition rt key req phase now
                  pure (send, event)
                let out' = case req of
                      LeiosBlockTxsRequest txs | not send -> unpickTxRequest peer txs out
                      _ -> out
                pure (out', result)
              emit [event]
              pure dispatch
          , withReplyHandler = \action ->
              action `finally` do
                now <- getMonotonicTime
                atomically (A.finishHandler client command now) >>= emit
          }
  case req of
    LeiosBlockRequest body ->
      pure $
        MkSomeLeiosFetchJob
          actions
          (MsgLeiosBlockRequest (lbrPoint body))
          (\(MsgLeiosBlock bytes) -> processLeiosBlockWith writes ctx peer body bytes)
    LeiosBlockTxsRequest txReq@(MkLeiosBlockTxsRequest p _ (Jobs.MkLeiosJob offs _ _)) ->
      case NEIntSet.nonEmptySet offs of
        Nothing -> throwSTM (ExnLeiosBlockTxsRequestEmpty p)
        Just offsets -> case runExcept (txsBitmapFromTxIndices maxTxsPerEndorserBlock offsets) of
          Left err -> throwSTM (ExnLeiosBlockTxsRequestBitmap p err)
          Right txsBitmap ->
            pure $
              MkSomeLeiosFetchJob
                actions
                (MsgLeiosBlockTxsRequest p txsBitmap)
                (\(MsgLeiosBlockTxs txs) -> processLeiosBlockTxsWith writes ctx peer txReq txs)
 where
  peer = R.clientPeer client

-- | Two workers share a queue with room for two more validated bodies.
-- Only the workers look up local transactions and wait for database writes.
-- A full queue applies backpressure to the submitting client, outside the
-- outstanding-state lock. Its FIFO remains protected during the wait.
--
-- Enqueue and claim in one transaction. Cancellation before enqueue leaves
-- no claim. Once enqueued the work is independent of the peer. The node's
-- registry cancels the workers on shutdown, without a separate drain phase.
newBodyQueue ::
  IOLike m =>
  R.Runtime m peer ->
  m (LeiosPoint -> m () -> m Bool, m Void)
newBodyQueue rt = do
  queue <- newTBQueueIO 2
  let submit point prepare = atomically $ do
        claimed <- R.claimBody rt point
        when claimed $ writeTBQueue queue (point, prepare)
        pure claimed
      worker =
        forever $
          bracket
            (atomically $ readTBQueue queue)
            (\(point, _) -> atomically $ R.releaseBody rt point)
            snd
  pure (submit, worker)

-- | Take in an endorser block that arrived in reply to this request.
--
-- The hash is the whole of it: these bytes either are the endorser block we
-- asked for or they are not, and no announcement gets a say. Bytes that are
-- the right block but not the size the peer offered still cost the peer its
-- connection. Bytes larger than the ledger allows, referencing more
-- transaction bytes than it allows, referencing a transaction that must fail
-- its slot's maxTxSize check, or failing to decode, are never written, so the
-- node never offers them onward.
--
-- The hash is checked before the bytes are decoded. They decode at Dijkstra's
-- ledger version, the only era with endorser blocks.
--
-- The body is written with those of its transactions the node holds locally
-- ('writeBodyWithLocalTxs'), so it fetches only the rest.
processLeiosBlock ::
  forall peer m.
  IOLike m =>
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockRequest ->
  Serialised EndorserBlock ->
  m ()
processLeiosBlock = processLeiosBlockWith noWriteTrace

processLeiosBlockWith ::
  forall peer m.
  IOLike m =>
  WriteTrace m ->
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockRequest ->
  Serialised EndorserBlock ->
  m ()
processLeiosBlockWith writes ctx peer req bytes = do
  when (hashSerialisedEndorserBlock bytes /= requestedEbHash) $ do
    traceWith lfcTracer $
      TraceLeiosFetchClientBlockArrived peer point (fetchArrivalInvalid ebBytesSize)
    throwIO $ ExnLeiosBlockWrongHash point (hashSerialisedEndorserBlock bytes)
  -- Check peer faults before handing valid bytes to a node worker. As on
  -- the synchronous path, keep a valid body even if the peer lied about size.
  evaluate checkedEb >>= \case
    Left exn -> do
      modifyMVar_ lfcOutstanding $ pure . acquireEbBody point Jobs.emptyJobPool
      traceWith lfcTracer $
        TraceLeiosFetchClientBlockArrived peer point (fetchArrivalInvalid ebBytesSize)
      throwIO exn
    Right eb -> do
      received <- systemTimeCurrent (lfcSystemTime ctx)
      accepted <- lfcSubmitBody ctx point (prepareBody writes received ctx peer point eb ebBytesSize)
      unless accepted $
        traceWith lfcTracer $
          TraceLeiosFetchClientBlockArrived peer point (fetchArrivalExtra ebBytesSize)
  when (ebBytesSize /= lbrOfferedSize req) $
    throwIO $
      ExnLeiosBlockWrongSize point (lbrOfferedSize req) ebBytesSize
 where
  MkLeiosFetchClientContext
    { lfcOutstanding
    , lfcTracer
    } = ctx

  point = lbrPoint req
  requestedEbHash = pointEbHash point
  ebBytesSize = fromIntegral (BSL.length (unSerialised bytes))
  limits = lbrEbBounds req
  checkedEb
    | ebBytesSize > lebBodySize limits =
        Left $ ExnLeiosBlockTooBig point ebBytesSize (lebBodySize limits)
    | otherwise = case deserialiseEndorserBlock (Proxy @DijkstraEra) bytes of
        Left err -> Left $ ExnLeiosBlockUndecodable point err
        Right eb
          | lebTxsSize sizes > lebTxsSize limits ->
              Left $ ExnLeiosClosureTooBig point (lebTxsSize sizes) (lebTxsSize limits)
          | lebMaxSizeOfReferencedTx sizes > lebMaxSizeOfReferencedTx limits ->
              Left $
                ExnLeiosTxDefinitelyTooBig point (lebMaxSizeOfReferencedTx sizes) (lebMaxSizeOfReferencedTx limits)
          | otherwise -> Right eb
         where
          sizes = leiosEbByteSizes eb

-- | Recheck after queueing. Pruning or a local forge may have won the
-- race. Keep the existing cache lookup and database fill path.
prepareBody ::
  IOLike m =>
  WriteTrace m ->
  RelativeTime ->
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosPoint ->
  EndorserBlock ->
  BytesSize ->
  m ()
prepareBody writes received ctx peer point eb size = do
  fills <- withMVar (lfcOutstanding ctx) $ \outstanding ->
    case Map.lookup point (ebState outstanding) of
      Nothing -> pure (Left (fetchArrivalEvicted size))
      Just (MkEbState _ BodyAcquired{}) -> pure (Left (fetchArrivalExtra size))
      Just (MkEbState _ NoBody) -> Right <$> insertBody (lfcTxCache ctx) point eb
  case fills of
    Left arrival -> traceWith (lfcTracer ctx) $ TraceLeiosFetchClientBlockArrived peer point arrival
    Right (summary, localFills) -> do
      held <- writeBodyWithLocalTxs writes ctx point eb localFills summary
      settleBody received ctx peer point eb held
      receiptSettled writes

-- | Record the body as acquired at its point, now that its write has settled
-- and holds the txs at these offsets,
-- with jobs for the txs the point does not hold yet, and emit what is acquired.
-- Nothing if the point was pruned meanwhile, or another reply with it settled
-- first. Either way, trace the reply's arrival: its bytes were needed only if
-- it settled first.
--
-- The LeiosDB drops the writes of a point older than its promoted slot, which
-- reaches a block's slot once that block is copied to the ImmutableDB. The
-- fetch state normally prunes such a point first, but only timing ensures
-- that. Had the LeiosDB dropped a write first, a settle would emit an
-- acquisition of a point whose writes were dropped, as 'LeiosAcquisition'
-- allows.
settleBody ::
  IOLike m =>
  RelativeTime ->
  LeiosFetchClientContext m peer ->
  -- | the peer that sent it
  peer ->
  LeiosPoint ->
  EndorserBlock ->
  Set TxOffset ->
  m ()
settleBody received ctx peer point eb heldOffs = do
  -- Mask notification and state installation together: cancellation must not
  -- restore the old state after an acquisition was emitted, or a later reply
  -- could emit the acquisition again.
  let total = lebTxsSize (leiosEbByteSizes eb)
      local = sum [fromIntegral size | i <- Set.toList heldOffs, Just (_, size) <- [IntMap.lookup i refs]]
  initial <- evaluate (Coverage.beginCoverage total local)
  traces <- modifyMVarMasked lfcOutstanding $ \outstanding ->
    case Map.lookup point (ebState outstanding) of
      Nothing -> pure (outstanding, [arrived fetchArrivalEvicted])
      Just (MkEbState _onset BodyAcquired{}) -> pure (outstanding, [arrived fetchArrivalExtra])
      Just (MkEbState onset NoBody) -> do
        let
          jobPool =
            newLeiosJobPool (R.runtimeConfig (lfcRuntime ctx)) (refs `IntMap.withoutKeys` toIntSet heldOffs)
        atomically $ lfcNotify $ AcquiredEb point (encodeEndorserBlockSize eb)
        when (Jobs.nullJobPool jobPool) $
          atomically $
            lfcNotify $
              AcquiredEbTxs point
        let started =
              acquireEbBody
                point
                jobPool
                outstanding{closureCoverage = Map.alter (const initial) point (closureCoverage outstanding)}
            (updated, summaries)
              | Jobs.nullJobPool jobPool = finishPointCoverage point False started
              | otherwise = (started, [])
        pure
          ( updated
          , arrived fetchArrivalGood
              : TraceLeiosFetchClientBlockAcquired point (ageAt received onset)
              : [ TraceLeiosFetchClientBlockTxsAcquired point (ageAt received onset)
                | Jobs.nullJobPool jobPool
                ]
              ++ summaries
          )
  -- The write of these txs has landed at this point: record them, as fill
  -- sources for later endorser blocks referencing the same txs.
  _ <-
    insertLandedTxs
      lfcTxCache
      point
      [ MkLandedTx off txHash size (TxInserted ())
      | off <- Set.toList heldOffs
      , let (txHash, size) = refs IntMap.! off
      ]
  atomically $ W.notifyReadiness (R.runtimeReady (lfcRuntime ctx))
  mapM_ (emitAcquisition ctx) traces
 where
  MkLeiosFetchClientContext
    { lfcOutstanding
    , lfcTxCache
    , lfcNotify
    } = ctx
  refs = IntMap.fromList (zip [0 ..] (endorserBlockReferences eb))
  arrived bucket =
    TraceLeiosFetchClientBlockArrived peer point (bucket (encodeEndorserBlockSize eb))

-- | Write the body at this point together with the txs it references that the
-- node holds locally, so that it fetches none of them: txs the LeiosDB holds at
-- other points (the 'LocalFills'), and txs its mempool holds.
--
-- A tx the mempool holds is written from there rather than filled, which is
-- better in every way: the mempool validated it under a recent major protocol
-- version, which the LeiosTxCache then records, and its bytes are already in
-- memory, whereas 'writeEbBody' would have to copy a fill's bytes from another
-- point, which might have been garbage-collected already.
--
-- The mempool's txs go to 'writeEbBody' alongside the fills, rather than to
-- 'writeTxs', which is for txs that have passed the MsgLeiosBlockTxs commitment
-- check. Like a fill, a tx from the mempool has not been checked against this
-- body: it might not have the length the body declares for it, for example.
-- 'writeEbBody' writes it, as it writes a fill, only at the size the body
-- declares.
--
-- Returns, once the write lands, the offsets at which the point then holds its
-- txs.
--
-- It traces where the txs come from, along with the LeiosTxCache's summary of
-- taking the body in, if it did.
writeBodyWithLocalTxs ::
  IOLike m =>
  WriteTrace m ->
  LeiosFetchClientContext m peer ->
  LeiosPoint ->
  EndorserBlock ->
  LocalFills ->
  Maybe LeiosTxCacheInsertBodySummary ->
  m (Set TxOffset)
writeBodyWithLocalTxs writes ctx point eb localFills summary = do
  MkLeiosMempoolTxs inMempool protVer <- lfcMempoolTxs (Set.fromList (map fst refs))
  let fromMempool =
        [ (off, txHash, bytes)
        | (off, (txHash, _size)) <- zip [0 ..] refs
        , Just bytes <- [Map.lookup txHash inMempool]
        ]
      mempoolOffs = Set.fromList [off | (off, _, _) <- fromMempool]
      fills = localFills `Map.withoutKeys` mempoolOffs
  traceWith lfcTracer $
    TraceLeiosFetchClientBlockTxSources
      point
      MkLeiosBlockTxSources
        { btsLocalFills = length fills
        , btsMempool = length fromMempool
        , btsRemaining = length refs - length fills - length fromMempool
        }
      summary
  written <-
    writeEbBody
      lfcWriter
      point
      eb
      fills
      (Map.fromList [(off, bytes) | (off, _txHash, bytes) <- fromMempool])
  writerAccepted writes (Just (encodeEndorserBlockSize eb))
  heldOffs <- await written
  -- After the write, so that the LeiosTxCache holds a tx only once the LeiosDB
  -- holds it (even though that's not fundamentally required). 'settleBody'
  -- lands the rest of what the point holds.
  _ <-
    insertLandedTxs
      lfcTxCache
      point
      [ MkLandedTx off txHash (fromIntegral (BS.length bytes)) (TxValidated protVer)
      | (off, txHash, bytes) <- fromMempool
      , Set.member off heldOffs
      ]
  pure heldOffs
 where
  MkLeiosFetchClientContext{lfcMempoolTxs, lfcTxCache, lfcWriter, lfcTracer} = ctx
  refs = endorserBlockReferences eb

-- | 'lfcMempoolTxs' for a node that takes no txs from a mempool: none, with
-- version 0, which therefore describes no tx.
noMempoolTxsAndVersion0 :: Applicative m => Set TxHash -> m (LeiosMempoolTxs ByteString)
noMempoolTxsAndVersion0 _ = pure (MkLeiosMempoolTxs Map.empty minBound)

-- | Acquire an endorser block the node's own forge produced in this election,
-- as one that arrived with no peer: take its body into the LeiosTxCache, write
-- it together with all its txs, and once the write lands, record those txs in
-- the LeiosTxCache as validated, hold it with no job left ('holdForgedEb') and
-- emit the acquisitions not yet emitted at its point.
--
-- Its txs go to 'writeEbBody' with the body, as the mempool's txs do in
-- 'writeBodyWithLocalTxs', since they have not passed the MsgLeiosBlockTxs
-- commitment check that 'writeTxs' is for. Their bytes are not checked: the
-- forge built the body from these very txs. No tx is filled from another
-- point, since all of them are written.
--
-- So 'AcquiredEb', and with it the node's offer of the body, waits for the write
-- of the txs as well as the body.
acquireForgedEb ::
  IOLike m =>
  LeiosFetchClientContext m peer ->
  ElectionId ->
  ForgedEndorserBlock ->
  m ()
acquireForgedEb ctx elId forged = do
  received <- systemTimeCurrent lfcSystemTime
  _ <- insertBody lfcTxCache point eb
  written <-
    writeEbBody lfcWriter point eb mempty (Map.fromList (zip [0 ..] (toList (forgedEbTxs forged))))
  held <- await written
  -- The write of these txs has landed at this point: record them, as fill
  -- sources for later endorser blocks referencing the same txs.
  _ <-
    insertLandedTxs
      lfcTxCache
      point
      [ MkLandedTx off txHash size (TxValidated (forgedEbTxsProtVer forged))
      | (off, (txHash, size)) <- zip [0 ..] refs
      ]
  -- Mask notification and state installation together, as in 'settleBody'.
  (onset, acquired, summaries) <- modifyMVarMasked lfcOutstanding $ \outstanding -> do
    let (outstanding', acquired) = holdForgedEb elId ebHash (encodeEndorserBlockSize eb) outstanding
        finished = any (\case AcquiredEbTxs{} -> True; _ -> False) acquired
        start = Coverage.beginForgedCoverage (lebTxsSize (leiosEbByteSizes eb))
        tracked =
          outstanding'
            { closureCoverage = Map.insertWith (\_ old -> old) point start (closureCoverage outstanding')
            }
        (final, summaries)
          | not finished = (outstanding', [])
          | Set.size held == length refs = finishPointCoverage point True tracked
          | otherwise = (outstanding'{closureCoverage = Map.delete point (closureCoverage outstanding')}, [])
    atomically $ mapM_ lfcNotify acquired
    pure
      (final, (maybe SNothing ebStateOnset (Map.lookup point (ebState outstanding)), acquired, summaries))
  atomically $ W.notifyReadiness (R.runtimeReady (lfcRuntime ctx))
  for_ acquired $
    traceWith lfcTracer . \case
      AcquiredEb{} -> TraceLeiosFetchClientBlockAcquired point (ageAt received onset)
      AcquiredEbTxs{} -> TraceLeiosFetchClientBlockTxsAcquired point (ageAt received onset)
  mapM_ (emitAcquisition ctx) summaries
 where
  MkLeiosFetchClientContext
    { lfcTxCache
    , lfcWriter
    , lfcOutstanding
    , lfcNotify
    , lfcSystemTime
    , lfcTracer
    } = ctx
  eb = forgedEbBody forged
  ebHash = endorserBlockHash eb
  point = MkLeiosPoint (electionSlot elId) ebHash
  refs = endorserBlockReferences eb

-- | Take in transactions that arrived in reply to this request.
processLeiosBlockTxs ::
  forall peer m.
  (Ord peer, IOLike m) =>
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockTxsRequest ->
  V.Vector LeiosTx ->
  m ()
processLeiosBlockTxs = processLeiosBlockTxsWith noWriteTrace

processLeiosBlockTxsWith ::
  forall peer m.
  (Ord peer, IOLike m) =>
  WriteTrace m ->
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockTxsRequest ->
  V.Vector LeiosTx ->
  m ()
processLeiosBlockTxsWith writes ctx peer req@(MkLeiosBlockTxsRequest point jid (Jobs.MkLeiosJob offsets expected commitment)) txs = do
  received <- systemTimeCurrent (lfcSystemTime ctx)
  -- Charge the peer for a wrong count or size even when another copy
  -- already won. Only hash and write replies to jobs that remain pending.
  when (V.length txs /= count) $
    invalidReply $
      ExnLeiosBlockTxsWrongCount point count (V.length txs)
  when (bytes /= expected) $
    invalidReply $
      ExnLeiosBlockTxsJobMismatch point jid JobBytesSizeMismatch
  outstanding <- readMVar (lfcOutstanding ctx)
  (arrival, confirmed) <- case Map.lookup point (ebState outstanding) of
    Just (MkEbState _ (BodyAcquired pool))
      | Just _ <- Jobs.lookupJob jid pool -> ingest
      | otherwise -> pure (fetchArrivalExtra bytes, Nothing)
    _ -> pure (fetchArrivalEvicted bytes, Nothing)
  settleTxs received ctx peer req arrival confirmed
  for_ confirmed (const (receiptSettled writes))
 where
  count = IntSet.size offsets
  bytes = fromIntegral $ V.sum (V.map (BS.length . leiosTxBytes) txs)

  -- The peer decodes the bitmap in ascending offset order, the same
  -- order used to construct the commitment. The count check makes this
  -- zip exact, including jobs with gaps between offsets.
  ingest = do
    let landed =
          [ (off, hashLeiosTx tx, leiosTxBytes tx)
          | (off, tx) <- zip (IntSet.toAscList offsets) (V.toList txs)
          ]
        refs = [(h, fromIntegral (BS.length raw)) | (_, h, raw) <- landed]
    when (Jobs.jobCommitmentOfTxs refs /= commitment) $
      invalidReply $
        ExnLeiosBlockTxsJobMismatch point jid JobCommitmentMismatch
    -- Keep the reply on the client's FIFO through enqueue and settlement.
    -- A disconnect releases the pick even if the DB accepted the bytes.
    -- Concurrent copies can both reach this point and write identical bytes.
    written <-
      writeTxs (lfcWriter ctx) point (Map.fromDistinctAscList [(off, raw) | (off, _, raw) <- landed])
    writerAccepted writes Nothing
    await written
    arrival <-
      insertLandedTxs
        (lfcTxCache ctx)
        point
        [ MkLandedTx off h (fromIntegral (BS.length raw)) (TxInserted ())
        | (off, h, raw) <- landed
        ]

    pure (arrival, Just (fromIntegral count))

  invalidReply :: ExnLeiosFetchInvalidReply -> m a
  invalidReply exn = do
    traceWith (lfcTracer ctx) $
      TraceLeiosFetchClientTxsArrived peer point (fetchArrivalInvalid bytes)
    throwIO exn

-- | Retire this peer's pick and emit 'AcquiredEbTxs' only on the
-- transition to an empty job pool. A late copy can only release its pick.
--
-- See 'settleBody' on the LeiosDB's GC overtaking the fetch state's pruning.
settleTxs ::
  (Ord peer, IOLike m) =>
  RelativeTime ->
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockTxsRequest ->
  -- | The reply's bytes, classified against the cache when the write landed.
  FetchArrivalBytes ->
  -- | Transaction count if this handler wrote and awaited the job.
  Maybe Word32 ->
  m ()
settleTxs received ctx peer req@(MkLeiosBlockTxsRequest point jid (Jobs.MkLeiosJob _ bytes _)) arrival confirmed = do
  -- Mask notification and state installation together, as in 'settleBody'.
  traces <- modifyMVarMasked lfcOutstanding $ \outstanding -> do
    let outstanding' = completeTxRequest peer req outstanding
    case (Map.lookup point (ebState outstanding), Map.lookup point (ebState outstanding')) of
      ( Just (MkEbState _ (BodyAcquired before))
        , Just (MkEbState onset (BodyAcquired after))
        ) -> do
          -- Two copies can write concurrently. Only the one that finds
          -- this job still present under the lock contributes its bytes.
          let tracked
                | Just count <- confirmed
                , Just _ <- Jobs.lookupJob jid before =
                    outstanding'
                      { closureCoverage = Map.update (Coverage.confirmJob bytes count) point (closureCoverage outstanding')
                      }
                | otherwise = outstanding'
          if not (Jobs.nullJobPool before) && Jobs.nullJobPool after
            then do
              atomically $ lfcNotify $ AcquiredEbTxs point
              let (final, summaries) = finishPointCoverage point False tracked
              pure (final, TraceLeiosFetchClientBlockTxsAcquired point (ageAt received onset) : summaries)
            else pure (tracked, [])
      _ -> pure (outstanding', [])
  atomically $ W.notifyReadiness (R.runtimeReady (lfcRuntime ctx))
  mapM_ (emitAcquisition ctx) (TraceLeiosFetchClientTxsArrived peer point arrival : traces)
 where
  MkLeiosFetchClientContext{lfcOutstanding, lfcNotify} = ctx

-- Only the operation that completes the closure can publish its origins.
finishPointCoverage ::
  LeiosPoint ->
  -- | The forge supplied the remaining transactions.
  Bool ->
  LeiosOutstanding peer ->
  (LeiosOutstanding peer, [TraceLeiosFetchClientEvent peer])
finishPointCoverage point forged out =
  let (progress, remaining) = Map.updateLookupWithKey (\_ _ -> Nothing) point (closureCoverage out)
      summary = progress >>= Coverage.finishCoverage forged
   in ( out{closureCoverage = remaining}
      , [TraceLeiosFetchClientClosureSummary point value | Just value <- [summary]]
      )

-- A successful write of a validated job at a live point covers exactly
-- its requested offsets. Once promotion has passed the point, the writer
-- can drop writes silently. Omit the summary in that race. Never use the
-- trace check to decide acquisition or whether to ask for the job again.
emitAcquisition ::
  IOLike m => LeiosFetchClientContext m peer -> TraceLeiosFetchClientEvent peer -> m ()
emitAcquisition ctx event = case event of
  TraceLeiosFetchClientClosureSummary point _ -> do
    promoted <- writerPromotedSlot (lfcWriter ctx)
    when (pointSlotNo point >= promoted) emit
  _ -> emit
 where
  emit = traceWith (lfcTracer ctx) event

-- | How long after this onset @now@ is, if there is an onset.
ageAt :: RelativeTime -> StrictMaybe RelativeTime -> Maybe NominalDiffTime
ageAt now = \case
  SJust onset -> Just (diffRelTime now onset)
  SNothing -> Nothing

toIntSet :: Set TxOffset -> IntSet.IntSet
toIntSet = IntSet.fromDistinctAscList . Set.toAscList
