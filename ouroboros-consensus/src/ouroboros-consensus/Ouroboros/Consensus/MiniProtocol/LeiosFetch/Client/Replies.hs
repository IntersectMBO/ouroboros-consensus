{-# LANGUAGE BangPatterns #-}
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
  , ReplyOwnership (..)
  , requestReplyOwnership
  , emitContextObservations
  , ExnLeiosFetchInvalidReply (..)
  , ExnLeiosFetchRequestInvariantViolated (..)
  , JobMismatch (..)
  , awaitTerminate
  , nextLeiosFetchJob
  , processLeiosBlock
  , processLeiosBlockTxs
  , withBodyWorkers
  , acquireForgedEb
  , submitForgedEb
  ) where

import Cardano.Ledger.Binary (DecoderError)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import qualified Control.Concurrent.Class.MonadSTM.Strict as S
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Except (runExcept)
import Control.Tracer (Tracer, traceWith)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (fold, foldl', toList)
import qualified Data.IntMap.NonEmpty as NEIntMap
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.IntSet.NonEmpty as NEIntSet
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Time.Clock (NominalDiffTime)
import qualified Data.Vector.Strict as V
import Data.Word (Word64)
import Numeric.Natural (Natural)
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
  , EndorserBlock
  , EndorserBlockHash
  , ForgedEndorserBlock (..)
  , LeiosEbByteSizes (..)
  , LeiosPoint (..)
  , LeiosTx (..)
  , Serialised (..)
  , TxHash
  , TxOffset
  , deserialiseEndorserBlock
  , encodeEndorserBlockSize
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
  ( AlreadyEmitted (..)
  , EbFetchState (..)
  , EbState (..)
  , LeiosBlockRequest (..)
  , LeiosBlockTxsRequest (..)
  , LeiosFetchRequest (..)
  , LeiosFetchStaticEnv (..)
  , LeiosOutstanding (..)
  , abandonClosure
  , acquireEbBody
  , ebStateOnset
  , isFocusedPoint
  , newLeiosJobPool
  , settleReceivingFromForge
  , settleTxRequest
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.LocalReuse
  ( LocalReuse
  , PreparedTxs (..)
  , prepareBodyTxs
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.OwnedWork as Owned
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.ReceiptTasks as Receipts
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
  ( FetchArrivalBytes
  , FetchPhase (..)
  , FetchRoutine (..)
  , LeiosBlockTxSources (..)
  , TraceLeiosFetchClientEvent (..)
  , TraceLeiosFetchDetailEvent (..)
  , fetchArrivalEvicted
  , fetchArrivalExtra
  , fetchArrivalGood
  , fetchArrivalInvalid
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type (Message (..), txsBitmapFromTxIndices)
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Storage.LeiosDB.API
  ( BodyWriteReceipt (..)
  , LeiosDbWriter (..)
  , LocalFills
  , Promise (..)
  , TxWriteReceipt (..)
  )
import Ouroboros.Consensus.Util.IOLike
  ( Exception
  , IOLike
  , STM
  , StrictMVar
  , Time
  , atomically
  , catch
  , check
  , evaluate
  , finally
  , getMonotonicTime
  , labelThisThread
  , mask_
  , modifyMVar
  , modifyMVarMasked
  , myThreadId
  , readMVar
  , readTVar
  , retry
  , throwIO
  , throwSTM
  , throwTo
  )
import Ouroboros.Consensus.Util.SparseBitmap (SparseBitmapError)
import Ouroboros.Network.ControlMessage (ControlMessage (..), ControlMessageSTM)

-- | Attempt-scoped callbacks containing no payload. TX submissions transfer
-- to receipt tasks; complete bodies atomically transfer to the bounded node
-- pool before preparation. Original request identity remains available for
-- audit after its peer handler and physical credit have finished.
data ReplyOwnership m = ReplyOwnership
  { claimUsefulReply :: STM m Bool
  -- ^ Exclusively own this TX job's submission, unless another delivery owns it.
  , claimBodyReply :: STM m (Maybe Natural)
  -- ^ Convert this exact network-body claim to a local token. Compose with
  -- pool admission so neither ownership nor a slot can escape alone.
  , acceptedReply :: Time -> STM m (m ())
  -- ^ Observe actual writer acceptance and idempotently release any remaining
  -- physical credit. Emit the detached observation outside locks.
  , bodyWon :: BytesSize -> m ()
  -- ^ The owned body worker reports its useful write under the original
  -- request identity. Its byte count is unrelated to ordinary TX acceptance.
  , settledReceipt :: Time -> STM m (m ())
  -- ^ Settle this network receipt's claim and return its audit event. Bodies
  -- separately release their exact local token when their worker finishes.
  , abandonUnsubmitted :: STM m ()
  -- ^ Clear only this attempt's unaccepted network claims. Transferred local
  -- body claims remain the node worker's responsibility, even before its write.
  }

requestReplyOwnership ::
  (IOLike m, Ord peer) =>
  LeiosFetchClientContext m peer -> L.AttemptKey peer -> LeiosFetchRequest -> ReplyOwnership m
requestReplyOwnership ctx key req =
  ReplyOwnership
    { claimUsefulReply = R.claimUseful rt key
    , claimBodyReply = do
        useful <- R.claimUseful rt key
        if useful then R.transferBodyClaim rt key else pure Nothing
    , acceptedReply = \at -> do
        before <- readTVar (R.runtimeFacts rt)
        let released = Map.member key (L.leases (R.ledger before))
        R.acceptReply rt key (R.workOf req)
        accepted <- A.transition rt key req FetchWriterAccepted at
        refunded <- A.transition rt key req FetchResourceSettled at
        let !events = A.forceObservations ([accepted] ++ [refunded | released])
        pure (emitContextObservations ctx events)
    , bodyWon = \actual ->
        let !events = A.forceObservations [A.Routine key (FetchBodyWon (A.requestSummaryOf key req) actual)]
         in emitContextObservations ctx events
    , settledReceipt = \at -> do
        R.settleReceipt rt key (R.workOf req)
        event <- A.transition rt key req FetchReceiptSettled at
        pure (emitContextObservations ctx [event])
    , abandonUnsubmitted = R.clearUnsubmitted rt key (R.workOf req)
    }
 where
  rt = lfcRuntime ctx

-- | Emit observations detached from their captured snapshots. Call only after
-- STM and any owning outstanding-state lock.
emitContextObservations :: Monad m => LeiosFetchClientContext m peer -> [A.Observation peer] -> m ()
emitContextObservations ctx = A.emitObservations (lfcTracer ctx) (lfcDetailTracer ctx)

finishReplyReceipt :: IOLike m => ReplyOwnership m -> m ()
finishReplyReceipt ownership = do
  at <- getMonotonicTime
  emit <- atomically (settledReceipt ownership at)
  emit

-- | What every LeiosFetch client of the node shares.
data LeiosFetchClientContext m peer = MkLeiosFetchClientContext
  { lfcStaticEnv :: !LeiosFetchStaticEnv
  , lfcOutstanding :: !(StrictMVar m (LeiosOutstanding peer))
  , lfcReady :: !(W.Readiness m)
  -- ^ Wake the planner when a state change might unblock a fetch decision.
  , lfcRuntime :: !(R.Runtime m peer)
  -- ^ Physical request, FIFO service and pending-write ownership facts.
  , lfcTxCache :: !(LeiosTxCache m () VersionWord16 PackedEndorserBlock)
  -- ^ Records each validated tx with the major protocol version it was
  -- validated under. The Mempool and LeiosVoting validate a tx only under the
  -- current major version, so a recorded validation still holds exactly when
  -- its version matches the current one.
  , lfcReceiptTasks :: !(Receipts.ReceiptTasks m)
  -- ^ Node-owned submissions and accepted callbacks, independent of peer lifetime.
  , lfcLocalReuse :: !(LocalReuse m)
  -- ^ One mempool selection per admitted body. Verified local transactions
  -- and database fills share its combined body write.
  , lfcBodyWork :: !(Owned.OwnedWork m LeiosPoint (m ()))
  -- ^ Two shared entries, including queued, running and receipt-waiting bodies.
  , lfcBodyRetired :: !(LeiosPoint -> STM m Bool)
  -- ^ Retirement frontier used to wake capacity waits without holding the
  -- outstanding-state MVar. Logical relevance is rechecked before admission.
  , lfcWriter :: !(LeiosDbWriter m)
  , lfcNotify :: !(LeiosAcquisition -> STM m ())
  -- ^ Emit an acquisition to the rest of the node.
  --
  -- Called with asynchronous exceptions masked while holding 'lfcOutstanding',
  -- so this action must not block. If it ever uses a bounded queue, for
  -- example, revisit these under-lock uses: blocking STM remains interruptible
  -- even while masked.
  , lfcSystemTime :: !(SystemTime m)
  -- ^ For reporting how long after its announcement an endorser block arrived.
  , lfcDetailTracer :: !(Tracer m (TraceLeiosFetchDetailEvent peer))
  -- ^ Independently suppressible request lifecycle observations.
  , lfcTracer :: !(Tracer m (TraceLeiosFetchClientEvent peer))
  }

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
  | -- | Transactions arrived whose sizes are not the ones their endorser block
    -- declares, at these offsets, so the LeiosDB took none of them. An honest
    -- peer offers only a closure it holds, and its LeiosDB would not have taken
    -- these either.
    ExnLeiosBlockTxsWrongSize !LeiosPoint ![TxOffset]
  | ExnLeiosBlockUndecodable !LeiosPoint !DecoderError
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

-- | Blocks until this peer's client should stop.
awaitTerminate :: IOLike m => ControlMessageSTM m -> STM m ()
awaitTerminate control =
  control >>= \case
    Terminate -> pure ()
    Quiesce -> retry
    Continue -> retry

-- | Dequeue the next assigned request. The final dispatch check still runs
-- after any pipeline-slot wait; dequeuing does not commit the request to wire.
nextLeiosFetchJob ::
  (IOLike m, Ord peer) =>
  LeiosFetchClientContext m peer ->
  R.Client m peer ->
  STM m (SomeLeiosFetchJob LeiosPoint (Serialised EndorserBlock) LeiosTx m)
nextLeiosFetchJob ctx client =
  R.takeRequest client >>= maybe retry (uncurry toJob)
 where
  rt = R.clientRuntime client
  peer = R.clientPeer client
  actions key req =
    LeiosFetchJobActions
      { beforeDispatch = mask_ $ do
          (dispatch, events) <- modifyMVar (lfcOutstanding ctx) $ \out -> do
            now <- getMonotonicTime
            let wanted = isFocusedPoint (point req) out && needed req out
            dispatch <- if wanted then atomically (R.commitRequest client key) else pure False
            if dispatch
              then do
                event <- atomically (A.transition rt key req FetchDispatchCommitted now)
                pure (out, (True, [event]))
              else do
                event <- atomically $ R.discardAttempt rt key >> A.transition rt key req FetchObsoleteSkipped now
                pure (unpick req out, (False, [event]))
          emitContextObservations ctx events
          pure dispatch
      , beforeReceive = atomically (R.installReceiver client key)
      , withReplyHandler = \action ->
          action `finally` do
            now <- getMonotonicTime
            events <- atomically $ do
              before <- readTVar (R.runtimeFacts rt)
              let released = Map.member key (L.leases (R.ledger before))
                  oldHead = A.headSummary peer before
              R.finishHandler client key (R.workOf req) now
              following <- readTVar (R.runtimeFacts rt)
              finished <- A.transition rt key req FetchHandlerFinished now
              refunded <- A.transition rt key req FetchResourceSettled now
              pure ([refunded | released] ++ [finished] ++ A.headChanges oldHead (A.headSummary peer following))
            let !captured = A.forceObservations events
            emitContextObservations ctx captured
      }
  toJob key req = case req of
    LeiosBlockRequest body ->
      pure $
      MkSomeLeiosFetchJob
        (actions key req)
        (MsgLeiosBlockRequest (lbrPoint body))
        (\(MsgLeiosBlock eb) -> processLeiosBlock (requestReplyOwnership ctx key req) ctx peer body eb)
    LeiosBlockTxsRequest txReq@(MkLeiosBlockTxsRequest p jobs) ->
      case NEIntSet.nonEmptySet (foldMap (\(Jobs.MkLeiosJob offs _ _) -> offs) jobs) of
        Nothing -> throwSTM (ExnLeiosBlockTxsRequestEmpty p)
        Just offsets -> case runExcept (txsBitmapFromTxIndices maxTxsPerEndorserBlock offsets) of
          Left err -> throwSTM (ExnLeiosBlockTxsRequestBitmap p err)
          Right txsBitmap ->
            pure $
              MkSomeLeiosFetchJob
                (actions key req)
                (MsgLeiosBlockTxsRequest p txsBitmap)
                (\(MsgLeiosBlockTxs txs) -> processLeiosBlockTxs (requestReplyOwnership ctx key req) ctx peer txReq txs)
  point = L.workPoint . R.workOf
  needed req out = case Map.lookup (point req) (ebState out) of
    Just (MkEbState _ state) -> case (req, state) of
      (LeiosBlockRequest{}, NoBody) -> True
      (LeiosBlockTxsRequest (MkLeiosBlockTxsRequest _ jobs), BodyAcquired pool) -> not (IntMap.null (Jobs.restrictToPending (NEIntMap.toMap jobs) pool))
      _ -> False
    Nothing -> False
  unpick (LeiosBlockTxsRequest req) = settleTxRequest peer req IntSet.empty
  unpick _ = id

-- | Validate a complete body, then hand useful work to the bounded node pool.
-- A peer's false declared size is enforced only after preserving its valid body.
-- Raw body identity and bounds are checked before inner decoding or shared locks.
processLeiosBlock ::
  forall peer m.
  IOLike m =>
  ReplyOwnership m ->
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockRequest ->
  Serialised EndorserBlock ->
  m ()
processLeiosBlock ownership ctx peer req bytes =
  mask_ $
    Receipts.withReceiptSubmission
      (lfcReceiptTasks ctx)
      ( do
          when (hashSerialisedEndorserBlock bytes /= pointEbHash point) $ do
            traceWith (lfcTracer ctx) $
              TraceLeiosFetchClientBlockArrived peer point (fetchArrivalInvalid actual)
            throwIO $ ExnLeiosBlockWrongHash point (hashSerialisedEndorserBlock bytes)
          verdict <- evaluate checkedEb
          now <- systemTimeCurrent (lfcSystemTime ctx)
          let enqueue = do
                delivery <- modifyMVar (lfcOutstanding ctx) $ \out -> do
                  result <- case verdict of
                    Left exn -> pure (BodyTooBig exn)
                    Right eb -> case Map.lookup point (ebState out) of
                      Nothing -> pure (BodyDiscarded (fetchArrivalEvicted actual))
                      Just (MkEbState _ NoBody) -> atomically $ do
                        stopped <- R.runtimeClosing (lfcRuntime ctx)
                        retired <- lfcBodyRetired ctx point
                        facts <- readTVar (R.runtimeFacts (lfcRuntime ctx))
                        if stopped || retired
                          then pure (BodyDiscarded (fetchArrivalEvicted actual))
                          else
                            if Map.member (L.Body point) (R.pending facts) || Set.member point (R.localForges facts)
                              then pure (BodyDiscarded (fetchArrivalExtra actual))
                              else do
                                available <- Owned.canSubmitWork (lfcBodyWork ctx) point
                                if not available
                                  then pure BodyWaiting
                                  else do
                                    token <- claimBodyReply ownership
                                    case token of
                                      Nothing -> pure (BodyDiscarded (fetchArrivalExtra actual))
                                      Just local -> do
                                        _ <-
                                          Owned.submitWork
                                            (lfcBodyWork ctx)
                                            point
                                            ( runUsefulBody ctx peer point eb now local (Just ownership)
                                                `finally` atomically (R.settleLocalBody (lfcRuntime ctx) point local)
                                            )
                                        pure BodyQueued
                      _ -> pure (BodyDiscarded (fetchArrivalExtra actual))
                  pure ((case result of BodyTooBig _ -> acquireEbBody point Jobs.emptyJobPool out; _ -> out), result)
                case delivery of
                  BodyWaiting -> waitForBodyCapacity ctx point >> enqueue
                  BodyQueued -> atomically $ W.notifyReadiness (lfcReady ctx)
                  BodyTooBig exn -> do
                    traceWith (lfcTracer ctx) $
                      TraceLeiosFetchClientBlockArrived peer point (fetchArrivalInvalid actual)
                    throwIO exn
                  BodyDiscarded arrival -> traceWith (lfcTracer ctx) $ TraceLeiosFetchClientBlockArrived peer point arrival
          enqueue
          when (actual /= lbrOfferedSize req) $
            throwIO $
              ExnLeiosBlockWrongSize point (lbrOfferedSize req) actual
      )
      `finally` atomically (abandonUnsubmitted ownership)
 where
  point = lbrPoint req
  actual = fromIntegral (BSL.length (unSerialised bytes))
  limits = lbrEbBounds req
  checkedEb
    | actual > lebBodySize limits = Left $ ExnLeiosBlockTooBig point actual (lebBodySize limits)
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

-- | No capacity wait occurs under the outstanding-state MVar. A useful owner,
-- forge, retirement or closing can end the wait even while unrelated entries
-- remain full. Admission always rechecks logical state under the MVar.
waitForBodyCapacity :: IOLike m => LeiosFetchClientContext m peer -> LeiosPoint -> m ()
waitForBodyCapacity ctx point = atomically $ do
  stopped <- R.runtimeClosing (lfcRuntime ctx)
  retired <- lfcBodyRetired ctx point
  facts <- readTVar (R.runtimeFacts (lfcRuntime ctx))
  available <- Owned.canSubmitWork (lfcBodyWork ctx) point
  check
    ( stopped
        || retired
        || available
        || Map.member (L.Body point) (R.pending facts)
        || Set.member point (R.localForges facts)
    )

data BodyDelivery
  = BodyTooBig !ExnLeiosFetchInvalidReply
  | BodyDiscarded !FetchArrivalBytes
  | BodyWaiting
  | BodyQueued

-- | All admitted body work shares the two-entry bound through durable receipt
-- reconciliation. The action stored in an entry owns its immutable input and
-- exact local token; there is no second body receipt callback retaining it.
withBodyWorkers :: IOLike m => LeiosFetchClientContext m peer -> m a -> m a
withBodyWorkers ctx = Owned.withOwnedWorkN 2 (lfcBodyWork ctx) (\_ operation -> operation >> pure (pure False))

runUsefulBody ::
  IOLike m =>
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosPoint ->
  EndorserBlock ->
  RelativeTime ->
  Natural ->
  Maybe (ReplyOwnership m) ->
  m ()
runUsefulBody ctx peer point eb now token ownership = do
  needed <- bodyStillNeeded ctx point
  if not needed
    then traceUnusedBody ctx peer point eb
    else do
      PreparedTxs{preparedBytes, preparedValidated} <-
        prepareBodyTxs
          (lfcLocalReuse ctx)
          (R.runtimeClosing (lfcRuntime ctx))
          (zip [0 ..] (endorserBlockReferences eb))
      -- A point may retire while waiting for the source. Never enter the writer
      -- for an operation already known to have lost its logical relevance.
      current <- bodyStillNeeded ctx point
      if not current
        then traceUnusedBody ctx peer point eb
        else do
          let supplied = IntSet.fromList (map fst preparedBytes)
              collect acc off _hash _size loc
                | IntSet.member off supplied = acc
                | otherwise = snocLocated acc off loc
          -- Retain this body-bearing point after preparation and the relevance
          -- recheck. Its cache entry is not proof that the write below landed.
          -- See @docs/fetch-policy/leiosfetch-improved.md#cache-retention@.
          (summary, fills) <-
            insertBodyAndFoldl' (lfcTxCache ctx) point (packEndorserBlock eb) Map.empty collect
          validated <- evaluate $ Map.fromList preparedValidated
          written <- writeEbBody (lfcWriter ctx) point eb fills (Map.fromList preparedBytes)
          forM_ ownership $ \owner -> do
            at <- getMonotonicTime
            emit <- atomically (acceptedReply owner at)
            bodyWon owner (lebBodySize (leiosEbByteSizes eb))
            emit
          atomically $ R.acceptLocalBody (lfcRuntime ctx) point token
          traceWith (lfcTracer ctx) $
            TraceLeiosFetchClientBlockTxSources
              point
              ( MkLeiosBlockTxSources
                  (length fills)
                  (length preparedBytes)
                  (length (endorserBlockReferences eb) - length fills - length preparedBytes)
              )
              summary
          settleBody ctx peer point eb now validated written
          forM_ ownership finishReplyReceipt

bodyStillNeeded :: IOLike m => LeiosFetchClientContext m peer -> LeiosPoint -> m Bool
bodyStillNeeded ctx point = do
  out <- readMVar (lfcOutstanding ctx)
  pure $ case Map.lookup point (ebState out) of
    Just (MkEbState _ NoBody) -> True
    _ -> False

-- A queued reply can lose relevance before preparation. Its bytes still
-- receive a disposition even when no storage request was admitted.
traceUnusedBody ::
  IOLike m => LeiosFetchClientContext m peer -> peer -> LeiosPoint -> EndorserBlock -> m ()
traceUnusedBody ctx peer point eb = do
  out <- readMVar (lfcOutstanding ctx)
  let bucket = case Map.lookup point (ebState out) of
        Just (MkEbState _ BodyAcquired{}) -> fetchArrivalExtra
        Just (MkEbState _ ReceivingFromForge{}) -> fetchArrivalExtra
        _ -> fetchArrivalEvicted
  traceWith (lfcTracer ctx) $
    TraceLeiosFetchClientBlockArrived peer point (bucket (lebBodySize (leiosEbByteSizes eb)))

-- | Record the body as acquired at its point, now that its write is durable,
-- with jobs for the txs the point does not hold yet, and emit what is acquired.
-- Nothing if the point was pruned meanwhile, or another delivery of it settled
-- first. Either way, trace a delivered body's arrival: its bytes were needed
-- only if it settled first. Cache capacity does not invalidate a positive receipt.
--
-- The LeiosDB's GC can overtake a callback after its write committed. A
-- receipt confirms presence at commit, not a pin through notification
-- consumption. Fetch settlement ignores retired points, and each subscriber
-- independently filters retired acquisitions:
--
-- * The ChainDB (@acquiredEbsRunner@) ignores 'AcquiredEb', and records
--   'AcquiredEbTxs' only for a point no older than the slot it last pruned its
--   acquired set to. It prunes that set to the promoted slot right after the
--   promotion, so ChainSel sees an acquisition of a dropped point at most until
--   then. Nor could it act on one: a block certifying that point would fork
--   off below the immutable tip.
--
-- * The LeiosNotify log offers a point only while it holds a live announcement
--   at that point, and by configuration announcements expire before reaching
--   the immutable tip (@maxAnnouncementAgeSend@).
settleBody ::
  IOLike m =>
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosPoint ->
  EndorserBlock ->
  -- | when the body arrived
  RelativeTime ->
  Map TxHash VersionWord16 ->
  Promise m BodyWriteReceipt ->
  m ()
settleBody ctx peer point eb now validated bodyWritten = do
  labelThisThread "LeiosFetch.settleBody"
  receipt <- await bodyWritten
  case receipt of
    BodyUnavailable -> pure ()
    BodyPresent confirmed -> do
      let held = toIntSet confirmed
      let heldOffs = IntSet.toAscList held
      -- Mask notification and state installation together: cancellation must not
      -- restore the old state after an acquisition was emitted, or a later reply
      -- could emit the acquisition again.
      traces <- modifyMVarMasked lfcOutstanding $ \outstanding ->
        case Map.lookup point (ebState outstanding) of
          Nothing -> pure (outstanding, notFirst fetchArrivalEvicted)
          Just (MkEbState _onset BodyAcquired{}) -> pure (outstanding, notFirst fetchArrivalExtra)
          -- Only the forge's writes settle it.
          Just (MkEbState _onset ReceivingFromForge{}) -> pure (outstanding, notFirst fetchArrivalExtra)
          Just (MkEbState onset NoBody) -> do
            let
              jobPool =
                newLeiosJobPool lfcStaticEnv (refs `IntMap.withoutKeys` IntSet.fromList heldOffs)
            atomically $ do
              lfcNotify $ AcquiredEb point (encodeEndorserBlockSize eb)
              when (Jobs.nullJobPool jobPool) $
                lfcNotify $
                  AcquiredEbTxs point
            let initialized =
                  withInitialCoverage
                    point
                    (lebTxsSize (leiosEbByteSizes eb))
                    (sum [fromIntegral (snd (refs IntMap.! offset)) | offset <- heldOffs])
                    (acquireEbBody point jobPool outstanding)
                (updated, summary) =
                  if Jobs.nullJobPool jobPool
                    then finishPointCoverage point False initialized
                    else (initialized, Nothing)
            pure
              ( updated
              , first
                  : TraceLeiosFetchClientBlockAcquired point (ageAt now onset)
                  : [ TraceLeiosFetchClientBlockTxsAcquired point (ageAt now onset)
                    | Jobs.nullJobPool jobPool
                    ]
                  ++ [TraceLeiosFetchClientClosureSummary point value | Just value <- [summary]]
              )
      -- These bytes are durable now: advertise them as fill sources for later
      -- endorser blocks referencing the same txs.
      recordConfirmedBodyTxs lfcTxCache point refs validated (Set.fromList heldOffs)
      atomically $ W.notifyReadiness lfcReady
      mapM_ (traceWith lfcTracer) traces
 where
  MkLeiosFetchClientContext
    { lfcStaticEnv
    , lfcOutstanding
    , lfcReady
    , lfcTxCache
    , lfcNotify
    , lfcTracer
    } = ctx
  refs = IntMap.fromList (zip [0 ..] (endorserBlockReferences eb))
  arrived bucket =
    TraceLeiosFetchClientBlockArrived peer point (bucket (lebBodySize (leiosEbByteSizes eb)))
  first = arrived fetchArrivalGood
  notFirst bucket = [arrived bucket]

-- | Acquire, at this point, an endorser block the node's own forge produced, as
-- one that arrived with no peer: take its body into the LeiosTxCache, write it
-- with all its txs, take those into the LeiosTxCache as validated, and
-- settle the point once the combined write is durable ('settleForgedEb').
--
-- Its txs go to 'writeEbBody' with the body, rather than 'writeTxs', since
-- they have not passed the MsgLeiosBlockTxs commitment check. Their bytes are
-- not checked: the forge built the body from these very txs. No tx is filled from another
-- point, since all of them are written.
--
-- So 'AcquiredEb', and with it the node's offer of the body, waits for the txs
-- write in the same transaction as the body.
acquireForgedEb ::
  IOLike m =>
  LeiosFetchClientContext m peer ->
  LeiosPoint ->
  ForgedEndorserBlock ->
  m ()
acquireForgedEb ctx point forged = void $ submitForgedEb ctx point forged

-- | Submit under the receipt group and return a joinable positive-completion
-- observation. Writer admission returns to the forge caller before durability;
-- the owned operation remains coalescible until its receipt has settled.
-- Nothing means closing rejected the submission, not a promise to wait for.
submitForgedEb ::
  IOLike m =>
  LeiosFetchClientContext m peer ->
  LeiosPoint ->
  ForgedEndorserBlock ->
  m (Maybe (STM m Bool))
submitForgedEb ctx point forged = Receipts.withReceiptSubmissionResult (lfcReceiptTasks ctx) $ do
  completed <- S.newEmptyTMVarIO
  now <- systemTimeCurrent lfcSystemTime
  _ <- insertBody lfcTxCache point (packEndorserBlock eb)
  version <- evaluate (forgedEbTxsProtVer forged)
  written <-
    writeEbBody lfcWriter point eb Map.empty (Map.fromList (zip [0 ..] (toList (forgedEbTxs forged))))
  Receipts.forkReceipt
    (lfcReceiptTasks ctx)
    ( do
        confirmed <- settleForgedEb ctx point eb now version written
        atomically $ S.putTMVar completed confirmed
    )
  pure (S.readTMVar completed)
 where
  MkLeiosFetchClientContext{lfcTxCache, lfcWriter, lfcSystemTime} = ctx
  eb = forgedEbBody forged

-- | Record the forge's endorser block as acquired at this point, with no job
-- left, now that its write is durable, and emit what of its acquisition the
-- node had not already emitted there ('settleReceivingFromForge').
settleForgedEb ::
  IOLike m =>
  LeiosFetchClientContext m peer ->
  LeiosPoint ->
  EndorserBlock ->
  -- | when the forge handed it over
  RelativeTime ->
  VersionWord16 ->
  -- | the offsets of the txs the point holds once the writes are durable
  Promise m BodyWriteReceipt ->
  m Bool
settleForgedEb ctx point eb now version written = do
  receipt <- await written
  case receipt of
    BodyUnavailable -> pure False
    BodyPresent confirmed -> do
      let heldOffs = Set.toAscList confirmed
      let complete = IntMap.keysSet refs `IntSet.isSubsetOf` IntSet.fromList heldOffs
      -- Mask notification and state installation together, as in 'settleBody'.
      (current, acquired) <- modifyMVarMasked lfcOutstanding $ \outstanding -> do
        -- Submission alone does not prove complete target possession. The forge
        -- supplies every exact TX in one transaction; an incomplete confirmation
        -- must not establish acquisition. Retirement still fences a receipt that
        -- is reconciled after its point was pruned.
        let (outstanding', toEmit) =
              if complete then settleReceivingFromForge point outstanding else (outstanding, Nothing)
            age = ageAt now $ maybe SNothing ebStateOnset $ Map.lookup point (ebState outstanding)
            (notifications, traces) = case toEmit of
              Just EmittedNothing ->
                ( [AcquiredEb point (encodeEndorserBlockSize eb), AcquiredEbTxs point]
                , [TraceLeiosFetchClientBlockAcquired point age, TraceLeiosFetchClientBlockTxsAcquired point age]
                )
              Just EmittedBody -> ([AcquiredEbTxs point], [TraceLeiosFetchClientBlockTxsAcquired point age])
              Just EmittedBodyAndClosure -> ([], [])
              Nothing -> ([], [])
        let mayFinish = not (null notifications)
            initialized =
              if not mayFinish || Map.member point (closureCoverage outstanding')
                then outstanding'
                else
                  outstanding'
                    { closureCoverage =
                        Map.insert
                          point
                          (Coverage.beginForgedCoverage (lebTxsSize (leiosEbByteSizes eb)))
                          (closureCoverage outstanding')
                    }
            (updated, summary) = if mayFinish then finishPointCoverage point True initialized else (outstanding', Nothing)
        atomically $ mapM_ lfcNotify notifications
        pure
          ( updated
          ,
            ( Map.member point (ebState updated)
            , traces ++ [TraceLeiosFetchClientClosureSummary point value | Just value <- [summary]]
            )
          )
      -- These bytes are durable now: advertise them as fill sources for later
      -- endorser blocks referencing the same txs.
      recordConfirmedBodyTxs
        lfcTxCache
        point
        refs
        (Map.fromList [(h, version) | (h, _size) <- IntMap.elems refs])
        (Set.fromList heldOffs)
      atomically $ W.notifyReadiness lfcReady
      mapM_ (traceWith lfcTracer) acquired
      pure (complete && current)
 where
  MkLeiosFetchClientContext{lfcOutstanding, lfcReady, lfcTxCache, lfcNotify, lfcTracer} = ctx
  refs = IntMap.fromList (zip [0 ..] (endorserBlockReferences eb))

-- | Publish confirmed held offsets once, selecting validation only from captured
-- facts. Cache eviction can make this a no-op; the receipt still settles work.
-- See @docs/fetch-policy/leiosfetch-improved.md#local-materialization-and-confirmation@.
recordConfirmedBodyTxs ::
  Monad m =>
  LeiosTxCache m () v b ->
  LeiosPoint ->
  IntMap.IntMap (TxHash, BytesSize) ->
  Map TxHash v ->
  Set.Set TxOffset ->
  m ()
recordConfirmedBodyTxs cache point refs validated held = do
  let landed =
        [ MkLandedTx off h size (maybe (TxInserted ()) TxValidated (Map.lookup h validated))
        | off <- Set.toAscList held
        , let (h, size) = refs IntMap.! off
        ]
      -- Force the metadata spine and strict records before the cache takes its lock.
      !() = foldl' (\() !_ -> ()) () landed
  void $ insertLandedTxs cache point landed

-- | Record a reusable location for the given transaction offset.
snocLocated :: LocalFills -> TxOffset -> Maybe TxLocation -> LocalFills
snocLocated acc off = \case
  Just loc -> Map.insert off loc acc
  Nothing -> acc

-- | Take in transactions that arrived in reply to this request.
processLeiosBlockTxs ::
  forall peer m.
  (Ord peer, IOLike m) =>
  ReplyOwnership m ->
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockTxsRequest ->
  V.Vector LeiosTx ->
  m ()
processLeiosBlockTxs ownership ctx peer req@(MkLeiosBlockTxsRequest point jobs) txs =
  mask_ $
    ( Receipts.withReceiptSubmission (lfcReceiptTasks ctx) $ do
        now <- systemTimeCurrent lfcSystemTime
        -- Cheap checks, without hashing, of the whole reply and of every covered
        -- job, so that an over-send is caught and punished even for a job we have
        -- since completed.
        when (V.length txs /= IntSet.size offsetsSet) $
          invalidReply $
            ExnLeiosBlockTxsWrongCount point (IntSet.size offsetsSet) (V.length txs)
        either invalidReply pure $
          NEIntMap.foldrWithKey
            (\i job acc -> checkJobSize point aligned (Jobs.MkLeiosJobId i) job >> acc)
            (Right ())
            jobs
        -- Only jobs still pending are hashed and ingested; a redundant delivery of a
        -- completed job, or a reply for an endorser block pruned meanwhile, is
        -- discarded. The read-then-complete race is benign: completion is monotonic,
        -- and writing a transaction again is harmless.
        outstanding0 <- readMVar lfcOutstanding
        let (pendingJobs, discardedAs) = case Map.lookup point (ebState outstanding0) of
              Just (MkEbState _onset (BodyAcquired jobPool)) ->
                (Jobs.restrictToPending (NEIntMap.toMap jobs) jobPool, fetchArrivalExtra)
              -- Pruned meanwhile, and perhaps referenced again since: txs are
              -- requested only once the body is held.
              Just (MkEbState _onset NoBody) -> (IntMap.empty, fetchArrivalEvicted)
              -- Our own forge is writing them.
              Just (MkEbState _onset ReceivingFromForge{}) -> (IntMap.empty, fetchArrivalExtra)
              Nothing -> (IntMap.empty, fetchArrivalEvicted)
            discarded =
              discardedAs $
                IntMap.foldr
                  (\(Jobs.MkLeiosJob _ bytes _) acc -> bytes + acc)
                  0
                  (IntMap.difference (NEIntMap.toMap jobs) pendingJobs)
        validated <-
          either invalidReply (pure . fold) $
            IntMap.traverseWithKey
              (\i job -> checkJobCommitment point aligned (Jobs.MkLeiosJobId i) job)
              pendingJobs
        claimed <- if null validated then pure False else atomically (claimUsefulReply ownership)
        let toIngest = if claimed then validated else []
            pendingExtra =
              if claimed
                then mempty
                else fetchArrivalExtra (sum [fromIntegral (BS.length bytes) | (_, _, bytes) <- validated])
        let !metadata =
              IntMap.fromList
                [(off, VerifiedTx txHash (fromIntegral (BS.length bytes))) | (off, txHash, bytes) <- toIngest]
        arrival <-
          classifyTxs
            lfcTxCache
            point
            [(h, size) | VerifiedTx h size <- IntMap.elems metadata]
        owner <- myThreadId
        txsWritten <-
          writeTxs lfcWriter point (Map.fromList [(off, bytes) | (off, _txHash, bytes) <- toIngest])
        acceptedAt <- getMonotonicTime
        emitAccepted <- atomically (acceptedReply ownership acceptedAt)
        -- The writer accepted this immutable job. Its node-owned callback survives
        -- subsequent cache/tracer waits and peer death. Protocol faults retain the
        -- original connection owner; storage failures go to node supervision.
        Receipts.forkReceipt (lfcReceiptTasks ctx) $
          ( settleTxs ctx peer req now metadata txsWritten
              `catch` \(fault :: ExnLeiosFetchInvalidReply) -> throwTo owner fault
          )
            `finally` finishReplyReceipt ownership
        emitAccepted
        traceWith lfcTracer $
          TraceLeiosFetchClientTxsArrived peer point (arrival <> discarded <> pendingExtra)
        atomically $ W.notifyReadiness lfcReady
    )
      `finally` atomically (abandonUnsubmitted ownership)
 where
  -- Logical jobs retire only in the accepted receipt callback above, after
  -- positive confirmation. Physical legacy byte refund remains on arrival.

  MkLeiosFetchClientContext
    { lfcOutstanding
    , lfcReady
    , lfcTxCache
    , lfcWriter
    , lfcSystemTime
    , lfcTracer
    } = ctx

  txBytess = V.map leiosTxBytes txs
  batchBytes = V.sum (V.map BS.length txBytess)
  -- The union of the covered jobs' offsets, ascending: the order the peer
  -- decoded our bitmap into, so it aligns position-wise with the arriving txs.
  offsetsSet = foldMap (\(Jobs.MkLeiosJob offs _ _) -> offs) jobs
  aligned = IntMap.fromList $ zip (IntSet.toAscList offsetsSet) (V.toList txs)

  invalidReply :: ExnLeiosFetchInvalidReply -> m a
  invalidReply exn = do
    traceWith lfcTracer $
      TraceLeiosFetchClientTxsArrived peer point (fetchArrivalInvalid (fromIntegral batchBytes))
    throwIO exn

-- | Retire the jobs of the request, now that the write of their txs is durable,
-- record in the LeiosTxCache where those txs are durably held, and emit
-- 'AcquiredEbTxs' if no job of the point remains.
--
-- Only fully confirmed jobs complete. Unconfirmed relevant work stays fetchable.
-- Per-transaction sizes are validated by 'checkJobCommitment' before writing.
-- The receipt's wrong-size diagnostic is retained defensively; it must never
-- turn rejected storage into a successful acquisition.
--
-- See 'settleBody' on the LeiosDB's GC overtaking the fetch state's pruning.
settleTxs ::
  (Ord peer, IOLike m) =>
  LeiosFetchClientContext m peer ->
  peer ->
  LeiosBlockTxsRequest ->
  -- | when the txs arrived
  RelativeTime ->
  -- | the offsets and hashes of the txs written
  IntMap.IntMap VerifiedTx ->
  -- | explicit confirmation after the transaction write commits
  Promise m TxWriteReceipt ->
  m ()
settleTxs ctx peer req@(MkLeiosBlockTxsRequest point _jobs) now written txsWritten = do
  labelThisThread "LeiosFetch.settleTxs"
  receipt <- await txsWritten
  let wrongSize = toIntSet (txWriteWrongSize receipt)
  -- Mask notification and state installation together, as in 'settleBody'.
  completed <- modifyMVarMasked lfcOutstanding $ \outstanding -> do
    let confirmedSizes =
          IntMap.map
            (\(VerifiedTx _ bytes) -> bytes)
            (IntMap.restrictKeys written (toIntSet (txWriteConfirmed receipt)))
        observed = case Map.lookup point (ebState outstanding) of
          Just (MkEbState _ BodyAcquired{}) ->
            outstanding
              { closureCoverage =
                  Map.update (Coverage.confirmNetwork confirmedSizes) point (closureCoverage outstanding)
              }
          _ -> outstanding
        outstanding' = settleTxRequest peer req (toIntSet (txWriteConfirmed receipt)) observed
    case (Map.lookup point (ebState outstanding), Map.lookup point (ebState outstanding')) of
      _
        | not (IntSet.null wrongSize) ->
            pure (abandonClosure point outstanding', Nothing)
      ( Just (MkEbState _ (BodyAcquired before))
        , Just (MkEbState onset (BodyAcquired after))
        )
          | txWriteBodyPresent receipt
          , not (Jobs.nullJobPool before)
          , Jobs.nullJobPool after -> do
              atomically $ lfcNotify $ AcquiredEbTxs point
              let (updated, summary) = finishPointCoverage point False outstanding'
              pure (updated, Just (onset, summary))
      _ -> pure (outstanding', Nothing)
  -- These bytes are durable now: advertise them as fill sources for later
  -- endorser blocks referencing the same txs.
  let landed =
        [ MkLandedTx off h size (TxInserted ())
        | (off, VerifiedTx h size) <-
            IntMap.toAscList (IntMap.restrictKeys written (toIntSet (txWriteConfirmed receipt)))
        ]
      !() = foldl' (\() !_ -> ()) () landed
  void $ insertLandedTxs lfcTxCache point landed
  atomically $ W.notifyReadiness lfcReady
  forM_ completed $ \(onset, summary) -> do
    traceWith lfcTracer $ TraceLeiosFetchClientBlockTxsAcquired point (ageAt now onset)
    forM_ summary $ \value -> traceWith lfcTracer (TraceLeiosFetchClientClosureSummary point value)
  -- The receipt owner forwards this protocol fault to the original client,
  -- if it still runs; storage failures instead reach node supervision.
  unless (IntSet.null wrongSize) $
    throwIO $
      ExnLeiosBlockTxsWrongSize point (IntSet.toList wrongSize)
 where
  MkLeiosFetchClientContext
    { lfcOutstanding
    , lfcReady
    , lfcTxCache
    , lfcNotify
    , lfcTracer
    } = ctx

-- | How long after this onset @now@ is, if there is an onset.
ageAt :: RelativeTime -> StrictMaybe RelativeTime -> Maybe NominalDiffTime
ageAt now = \case
  SJust onset -> Just (diffRelTime now onset)
  SNothing -> Nothing

-- | Cheap validation of one covered job against the commitment the request
-- carries for it: its arriving txs have its total byte size.
--
-- Assumes the reply has as many txs as its request has offsets (see
-- 'ExnLeiosBlockTxsWrongCount'), so every offset of the job has a tx.
--
-- Does /no/ hashing so that redundant\/"hedge" requests don't contend for
-- CPU. A peer that over-sends to create extra work is punished even if we
-- already did the (right amount of) CPU work for a peer that replied earlier,
-- without pointlessly repeating that CPU work.
checkJobSize ::
  LeiosPoint ->
  IntMap.IntMap LeiosTx ->
  Jobs.LeiosJobId ->
  Jobs.LeiosJob ->
  Either ExnLeiosFetchInvalidReply ()
checkJobSize point aligned jid (Jobs.MkLeiosJob offs expectedBytes _commitment)
  | fromIntegral (sum [BS.length (leiosTxBytes tx) | tx <- IntMap.elems sub]) /= expectedBytes =
      Left $ ExnLeiosBlockTxsJobMismatch point jid JobBytesSizeMismatch
  | otherwise = Right ()
 where
  -- just the txs from /this/ job
  sub = IntMap.restrictKeys aligned offs

-- | Content validation of one /pending/ job we intend to ingest: hash its
-- arriving txs and check their hashes against the job's commitment.
-- Gives those txs, with their hashes.
--
-- Only runs for the first reply for a job, in addition to 'checkJobSize'.
checkJobCommitment ::
  LeiosPoint ->
  IntMap.IntMap LeiosTx ->
  Jobs.LeiosJobId ->
  Jobs.LeiosJob ->
  Either ExnLeiosFetchInvalidReply [(Int, TxHash, BS.ByteString)]
checkJobCommitment point aligned jid (Jobs.MkLeiosJob offs _expectedBytes commitment)
  | Jobs.jobCommitmentOfTxs [(h, fromIntegral (BS.length bytes)) | (_, h, bytes) <- hashed]
      /= commitment =
      Left $ ExnLeiosBlockTxsJobMismatch point jid JobCommitmentMismatch
  | otherwise = Right hashed
 where
  -- Ascending by offset: the order the commitment hashes them in, and the key
  -- the LeiosDb stores the bytes under.
  hashed =
    [ (off, hashLeiosTx tx, leiosTxBytes tx)
    | (off, tx) <- IntMap.toAscList (IntMap.restrictKeys aligned offs)
    ]

-- | Strict, payload-free callback metadata. Retaining a lazy projection from
-- the received vector here would keep its bytes alive through the DB receipt.
data VerifiedTx = VerifiedTx !TxHash !BytesSize

withInitialCoverage ::
  LeiosPoint -> Word64 -> Word64 -> LeiosOutstanding peer -> LeiosOutstanding peer
withInitialCoverage point total local out =
  out
    { closureCoverage = case Coverage.beginCoverage total local of
        Nothing -> Map.delete point (closureCoverage out)
        Just value -> Map.insert point value (closureCoverage out)
    }

finishPointCoverage ::
  LeiosPoint ->
  Bool ->
  LeiosOutstanding peer ->
  (LeiosOutstanding peer, Maybe Coverage.ClosureSummary)
finishPointCoverage point forged out = case Map.lookup point (closureCoverage out) >>= Coverage.finishCoverage forged of
  Nothing -> (out, Nothing)
  Just (summary, updated) -> (out{closureCoverage = Map.insert point updated (closureCoverage out)}, Just summary)

toIntSet :: Set.Set TxOffset -> IntSet.IntSet
toIntSet = IntSet.fromList . Set.toAscList
