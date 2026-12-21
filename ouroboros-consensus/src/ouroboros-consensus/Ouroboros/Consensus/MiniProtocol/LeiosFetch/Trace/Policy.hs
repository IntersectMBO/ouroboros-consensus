{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}

-- | Capture scalar event fields with the operation they describe. Only
-- invoke tracers outside STM and the lock protecting the outstanding jobs.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy
  ( Observation (..)
  , emitObservations
  , forceObservations
  , requestSummaryOf
  , Batch
  , emptyBatch
  , collectAdmissions
  , admit
  , expireHeads
  , transition
  , observeSend
  , completeWire
  , finishHandler
  , invocationClosed
  , registrationRemoved
  ) where

import qualified Control.Concurrent.Class.MonadSTM.Strict as S
import Control.Tracer (Tracer, traceWith)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Word (Word32)
import Ouroboros.Consensus.Leios.Types (LeiosPoint)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.PeerPenalty as P
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Request (LeiosFetchRequest)
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Timing as T
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
import Ouroboros.Consensus.Util.IOLike

-- | The invocation key is captured now; it is never looked up by a tracer.
data Observation peer
  = Routine !(L.AttemptKey peer) !FetchRoutine
  | Detail !(L.AttemptKey peer) !FetchDetail

requestSummaryOf :: L.AttemptKey peer -> LeiosFetchRequest -> FetchRequest
requestSummaryOf key req = summary key (R.workOf req) (R.bytesOf req)

summary :: L.AttemptKey peer -> L.Work LeiosPoint -> Word32 -> FetchRequest
summary (L.AttemptKey _ _ ordinal) work bytes = case work of
  L.Body point -> FetchRequest ordinal point SNothing bytes
  L.Job point jid -> FetchRequest ordinal point (SJust (fromIntegral jid)) bytes

-- Each limit stops this kind of assignment for that peer for the
-- remainder of the pass. There are at most three reasons per peer.
data Batch peer = Batch ![Observation peer] !(Map.Map peer [FetchLimit])

emptyBatch :: Batch peer
emptyBatch = Batch [] Map.empty

-- | Fold the pass's pressure changes into the same batch, restoring
-- admission order before handing it to the two tracers.
collectAdmissions ::
  (IOLike m, Ord peer) =>
  R.Runtime m peer -> Batch peer -> m [Observation peer]
collectAdmissions rt (Batch backwards limits) = do
  changes <- atomically $ do
    st <- readTVar (R.runtimeFacts rt)
    let changed =
          [ (peer, session, fresh)
          | (peer, session) <- Map.toList (R.sessions st)
          , let fresh = sort (nub (Map.findWithDefault [] peer limits))
          , R.pressure session /= fresh
          ]
    case changed of
      [] -> pure []
      _ -> do
        let update sessions (peer, session, fresh) = Map.insert peer session{R.pressure = fresh} sessions
        writeTVar (R.runtimeFacts rt) st{R.sessions = foldl' update (R.sessions st) changed}
        pure $!
          forceObservations
            [ Detail
                (L.AttemptKey peer (R.invocation session) 0)
                (FetchPressureChanged fresh (R.usageSummary rt peer st))
            | (peer, session, fresh) <- changed
            ]
  pure (foldl' (flip (:)) changes backwards)

admit ::
  (IOLike m, Ord peer) =>
  R.Client m peer ->
  Time ->
  StrictMaybe FetchSelection ->
  LeiosFetchRequest ->
  Batch peer ->
  m (Either R.AdmissionRejection (L.AttemptKey peer), Batch peer)
admit client now selection req batch@(Batch earlier limits) = atomically $ do
  before <- readTVar (R.runtimeFacts rt)
  R.enqueueCommand client now req >>= \case
    Left rejection -> pure (Left rejection, refused rejection)
    Right (R.Command key _ (T.Snapshot rtt transfer cold source)) -> do
      after <- readTVar (R.runtimeFacts rt)
      let budget = FetchBudget (minimumServiceRate (R.runtimeConfig rt)) rtt transfer cold source
          request = requestSummaryOf key req
          !detail = Detail key (FetchAdmitted request budget now (R.usageSummary rt peer after) selection)
          owners = L.ownersOf work (R.ledger before)
          -- All existing owners are blocked. If this work is not the
          -- expired head at every owner, it is stranded behind one.
          atHead p = case R.wireQueue <$> Map.lookup p (R.sessions before) of
            Just (R.Wire _ h _ _ Seq.:<| _) -> h == work
            _ -> False
          cause = if all atHead owners then FetchOwnHeadExpiry else FetchBlockedFollower
          !events
            | Set.null owners = detail : earlier
            | otherwise =
                let !hedge = Routine key (FetchHedgeOpened request cause)
                 in hedge : detail : earlier
      pure (Right key, Batch events limits)
 where
  add limit = Batch earlier (Map.insertWith (++) peer [limit] limits)
  refused (R.ReservationRejected L.BodyCountLimit) = add FetchBodyCount
  refused (R.ReservationRejected L.TransactionCreditLimit) = add FetchTransactionCredit
  refused (R.ReservationRejected L.RequestCountLimit) = add FetchCommandCount
  refused _ = batch
  rt = R.clientRuntime client
  peer = R.clientPeer client
  work = R.workOf req

-- Compare the heads the coordinator just examined. Followers and queued
-- work cannot expire independently, so there is no scan of all leases.
expireHeads ::
  (IOLike m, Ord peer) =>
  R.Runtime m peer -> Time -> (L.Work LeiosPoint -> Bool) -> STM m [Observation peer]
expireHeads rt now needed = do
  before <- readTVar (R.runtimeFacts rt)
  let after = R.expireHeads now needed before
      expired peer session rest
        | R.blocked session
        , Just old <- Map.lookup peer (R.sessions before)
        , not (R.blocked old)
        , R.Wire key work bytes _ Seq.:<| _ <- R.wireQueue session =
            let request = summary key work bytes
                prior = R.closurePenalty old
                next = R.closurePenalty session
                penalty =
                  FetchPenaltyCharged
                    request
                    now
                    (P.penaltySnapshot prior)
                    (P.effectiveScore now prior)
                    (P.penaltySnapshot next)
             in [Routine key penalty | prior /= next]
                  ++ Detail key (FetchTransition request FetchSoftExpired now (R.usageSummary rt peer after))
                  : Routine key (FetchUpstreamChanged True)
                  : rest
        | otherwise = rest
  writeTVar (R.runtimeFacts rt) after
  pure $! forceObservations (Map.foldrWithKey expired [] (R.sessions after))

transition ::
  (IOLike m, Ord peer) =>
  R.Runtime m peer ->
  L.AttemptKey peer ->
  LeiosFetchRequest ->
  FetchPhase ->
  Time ->
  STM m (Observation peer)
transition rt key@(L.AttemptKey peer _ _) req phase at = do
  st <- readTVar (R.runtimeFacts rt)
  pure $! Detail key (FetchTransition (requestSummaryOf key req) phase at (R.usageSummary rt peer st))

-- Activation is possible on send return or when the previous handler
-- finishes. A reply may already have started its handler in either case.
activation :: R.Session m peer -> [Observation peer]
activation session
  | R.Wire key work bytes (Right clock) Seq.:<| _ <- R.wireQueue session
  , case R.receiving session of R.Handling{} -> False; _ -> True =
      let (start, limit, continuous) = T.headTiming (R.receiverReady session) clock
       in [Detail key (FetchHeadActivated (summary key work bytes) start limit continuous)]
  | otherwise = []

observeSend :: (IOLike m, Ord peer) => R.Client m peer -> Time -> STM m [Observation peer]
observeSend client at = do
  let rt = R.clientRuntime client
      peer = R.clientPeer client
  before <- readTVar (R.runtimeFacts rt)
  R.observeSend client at
  after <- readTVar (R.runtimeFacts rt)
  pure $! forceObservations $ case R.liveSession client before >>= R.sending of
    Nothing -> []
    Just (R.Wire key work bytes _) ->
      let detail = FetchTransition (summary key work bytes) FetchSendReturned at (R.usageSummary rt peer after)
       in Detail key detail : case R.liveSession client after of
            Just session
              | R.Wire headKey _ _ _ Seq.:<| _ <- R.wireQueue session
              , headKey == key ->
                  activation session
            _ -> []

completeWire ::
  (IOLike m, Ord peer) =>
  R.Client m peer -> Bool -> Time -> Time -> STM m [Observation peer]
completeWire client trailing arrived handling = do
  let rt = R.clientRuntime client
      peer = R.clientPeer client
  st <- readTVar (R.runtimeFacts rt)
  R.completeWire client trailing
  pure $! forceObservations $ case R.liveSession client st of
    Just session
      | R.Wire key work bytes _ Seq.:<| _ <- R.wireQueue session ->
          let event phase at = Detail key (FetchTransition (summary key work bytes) phase at (R.usageSummary rt peer st))
           in [event FetchReplyReceived arrived, event FetchHandlerStarted handling]
                ++ [Routine key (FetchUpstreamChanged False) | R.blocked session]
    _ -> []

finishHandler ::
  (IOLike m, Ord peer) =>
  R.Client m peer -> R.Command peer -> Time -> STM m [Observation peer]
finishHandler client (R.Command key req _) now = do
  let rt = R.clientRuntime client
  before <- readTVar (R.runtimeFacts rt)
  R.finishHandler client key now
  after <- readTVar (R.runtimeFacts rt)
  finished <- transition rt key req FetchHandlerFinished now
  refunded <- transition rt key req FetchResourceSettled now
  let released = Map.member key (L.leases (R.ledger before)) && Map.notMember key (L.leases (R.ledger after))
  pure $!
    forceObservations $
      if released
        then [refunded, finished] ++ maybe [] activation (R.liveSession client after)
        else [finished]

-- Exactly one terminal event per invocation, including when the driver
-- fails first and the registration bracket subsequently releases credit.
invocationClosed ::
  (IOLike m, Ord peer) =>
  R.Client m peer -> Bool -> STM m [Observation peer]
invocationClosed client failed = reportClose client (`FetchInvocationClosed` failed)

registrationRemoved ::
  (IOLike m, Ord peer) =>
  R.Runtime m peer -> peer -> STM m [Observation peer]
registrationRemoved rt peer = do
  st <- readTVar (R.runtimeFacts rt)
  case Map.lookup peer (R.sessions st) of
    Nothing -> pure []
    Just session -> reportClose (R.clientFor rt peer session) FetchRegistrationRemoved

reportClose ::
  (IOLike m, Ord peer) =>
  R.Client m peer -> (FetchUsage -> FetchRoutine) -> STM m [Observation peer]
reportClose client event = do
  let rt = R.clientRuntime client
      peer = R.clientPeer client
      key = L.AttemptKey peer (R.clientInvocation client) 0
      report = R.clientCloseReport client
      capture used = do
        S.writeTVar report R.Reported
        pure $! forceObservations [Routine key (event used)]
  S.readTVar report >>= \case
    R.Active -> readTVar (R.runtimeFacts rt) >>= capture . R.usageSummary rt peer
    R.Draining used -> capture used
    R.Reported -> pure []

-- | Force a captured batch before passing it to a tracer. This prevents an
-- unevaluated selector/hedge cause from retaining an old fact map
-- through a delayed production tracer. Strict observation fields evaluate
-- the scalar summaries; the pressure list also needs its spine and elements
-- evaluated. It is not an event-history buffer.
forceObservations :: [Observation peer] -> [Observation peer]
forceObservations events =
  let !() = foldl' detach () events
   in events
 where
  detach () (Detail _ (FetchPressureChanged limits _)) = foldl' (\() !_limit -> ()) () limits
  detach () !_event = ()

-- | Reports have already detached their bounded values inside the owner. This
-- function is called only after STM and the outer outstanding-state lock.
emitObservations ::
  Monad m =>
  Tracer m (TraceLeiosFetchClientEvent peer) ->
  Tracer m (TraceLeiosFetchDetailEvent peer) ->
  [Observation peer] ->
  m ()
emitObservations routine detail = mapM_ emit
 where
  emit (Routine (L.AttemptKey peer invocation _) value) = traceWith routine (TraceLeiosFetchClientPolicy peer invocation value)
  emit (Detail (L.AttemptKey peer invocation _) value) = traceWith detail (TraceLeiosFetchDetailEvent peer invocation value)
