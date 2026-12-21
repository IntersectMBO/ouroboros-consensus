{-# LANGUAGE BangPatterns #-}

-- | The decision loop reserves credit and assigns work. Each client advances
-- its own FIFO. Both use the same STM snapshot, including reservations that
-- have yet to reach the wire. No STM callback takes the outstanding-state lock.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime
  ( Runtime (..)
  , RuntimeState (..)
  , Session (..)
  , Client (..)
  , CloseReport (..)
  , Command (..)
  , Wire (..)
  , Receiving (..)
  , liveSession
  , usageSummary
  , enqueueCommand
  , RequestError (..)
  , AdmissionRejection (..)
  , newRuntime
  , openClient
  , clientFor
  , closeClient
  , closePeer
  , enqueueRequest
  , workOf
  , bytesOf
  , workEligible
  , takeRequest
  , commitRequest
  , observeSend
  , decoding
  , completeWire
  , finishHandler
  , claimBody
  , releaseBody
  , nextDeadline
  , expireHeads
  ) where

import qualified Control.Concurrent.Class.MonadSTM.Strict as S
import Control.Monad (when)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Sequence (Seq (..), (|>))
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import Numeric.Natural (Natural)
import Ouroboros.Consensus.Leios.Types (LeiosPoint)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.PeerPenalty as P
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Request
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Timing as T
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace (FetchLimit, FetchUsage (..))
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type (maxLeiosTxsRequestBytesSize)
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Util.IOLike

data RequestError = InvalidConfig String | SessionExists | OrdinalExhausted
  deriving Show
instance Exception RequestError

data AdmissionRejection
  = SourceClosed
  | SourceBlocked
  | WorkIneligible
  | ProtocolInvalid
  | ReservationRejected !L.AdmissionError
  deriving (Eq, Show)

data Runtime m peer = Runtime
  { runtimeConfig :: !LeiosFetchStaticEnv
  , runtimeFacts :: !(StrictTVar m (RuntimeState m peer))
  , runtimeReady :: !(W.Readiness m)
  }

data RuntimeState m peer = RuntimeState
  { sessions :: !(Map peer (Session m peer))
  , ledger :: !(L.Ledger peer LeiosPoint)
  , pendingBodies :: !(Set LeiosPoint)
  -- ^ Validated bodies in the shared queue or one of its two workers.
  -- A worker releases the claim, even if the submitting peer has left.
  , nextInvocation :: !Natural
  }

-- | One invocation of the mini-protocol. A registration can outlive it.
-- A fresh queue per invocation prevents a replacement client from taking
-- commands intended for its predecessor.
data Session m peer = Session
  { invocation :: !Natural
  , bigLedger :: !Bool
  , connectionRtt :: !(STM m (Maybe T.RttObservation))
  , nextOrdinal :: !Word64
  , queued :: !(TQueue m (Command peer))
  , wireQueue :: !(Seq (Wire peer))
  , receiverReady :: !(Maybe Time)
  , receiving :: !Receiving
  , blocked :: !Bool
  -- ^ The head has expired and its reply has not arrived.
  , closurePenalty :: !P.Penalty
  , sending :: !(Maybe (Wire peer))
  -- ^ The reply may finish before send returns. Only one send can be in progress.
  , pressure :: ![FetchLimit]
  -- ^ Last limits reported by the decision loop.
  , closeReport :: !(S.StrictTVar m CloseReport)
  -- ^ The driver can keep draining after the session leaves the map.
  }

-- | The driver and registration bracket can finish in either order.
-- A demoted client releases its credit when it starts draining, so save
-- that snapshot until the driver can report the outcome.
data CloseReport = Active | Draining !FetchUsage | Reported

-- | 'Handling' records whether the decoder left input for the next
-- reply. In that case 'finishHandler' resumes in 'Decoding'.
data Receiving = AwaitingInput | Decoding | Handling !Bool
  deriving Eq

data Command peer = Command
  { commandKey :: !(L.AttemptKey peer)
  , commandRequest :: !LeiosFetchRequest
  , commandBudget :: !T.Snapshot
  }

-- | Only the typed receiver needs the request itself after dispatch.
data Wire peer = Wire !(L.AttemptKey peer) !(L.Work LeiosPoint) !Word32 !(Either T.Snapshot T.Clock)

data Client m peer = Client
  { clientRuntime :: !(Runtime m peer)
  , clientPeer :: !peer
  , clientInvocation :: !Natural
  , clientQueue :: !(TQueue m (Command peer))
  , clientCloseReport :: !(S.StrictTVar m CloseReport)
  }

newRuntime :: IOLike m => LeiosFetchStaticEnv -> m (Runtime m peer)
newRuntime cfg = do
  checked <- either (throwIO . InvalidConfig) pure (validateLeiosFetchStaticEnv maxIngressBytes cfg)
  facts <- uncheckedNewTVarM (RuntimeState Map.empty L.emptyLedger Set.empty 0)
  Runtime checked facts <$> atomically W.newReadiness

clientFor :: Runtime m peer -> peer -> Session m peer -> Client m peer
clientFor rt peer session = Client rt peer (invocation session) (queued session) (closeReport session)

openClient ::
  (IOLike m, Ord peer) =>
  Runtime m peer -> peer -> Bool -> STM m (Maybe T.RttObservation) -> STM m (Client m peer)
openClient rt peer big rtt = do
  st <- readTVar (runtimeFacts rt)
  when (Map.member peer (sessions st)) (throwSTM SessionExists)
  queue <- newTQueue
  report <- S.newTVar Active
  let n = nextInvocation st
      session = Session n big rtt 0 queue Seq.empty Nothing AwaitingInput False P.emptyPenalty Nothing [] report
  writeTVar
    (runtimeFacts rt)
    st{sessions = Map.insert peer session (sessions st), nextInvocation = n + 1}
  W.notifyReadiness (runtimeReady rt)
  pure (clientFor rt peer session)

liveSession :: Ord peer => Client m peer -> RuntimeState m peer -> Maybe (Session m peer)
liveSession client st = do
  session <- Map.lookup (clientPeer client) (sessions st)
  if invocation session == clientInvocation client then Just session else Nothing

usageSummary :: Ord peer => Runtime m peer -> peer -> RuntimeState m peer -> FetchUsage
usageSummary rt peer state =
  let L.Usage bytes bodies _ = L.usage peer (ledger state)
      cfg = runtimeConfig rt
      limit = case Map.lookup peer (sessions state) of
        Just session | bigLedger session -> maxRequestedBytesSizePerBigLedgerPeer cfg
        _ -> maxRequestedBytesSizePerPeer cfg
   in FetchUsage bytes bodies limit (maxBodiesPerPeer cfg)

-- | Any of a connection's protocols can end its registration. The peer
-- here includes its registration number, so it cannot name a newer one.
closePeer :: (IOLike m, Ord peer) => Runtime m peer -> peer -> STM m ()
closePeer rt peer = do
  st <- readTVar (runtimeFacts rt)
  case Map.lookup peer (sessions st) of
    Nothing -> pure ()
    Just session -> () <$ closeClient (clientFor rt peer session)

-- | Withdraw this invocation from scheduling. The registration bracket
-- separately returns its picks under the outstanding-state lock. Until
-- then the picks count toward multiplicity, but they cannot cover a job
-- because assignment only counts picks of responsive sessions.
closeClient :: (IOLike m, Ord peer) => Client m peer -> STM m Bool
closeClient client@Client{clientRuntime = rt, clientPeer = peer} = do
  st <- readTVar (runtimeFacts rt)
  case liveSession client st of
    Nothing -> pure False
    Just session -> do
      report <- S.readTVar (closeReport session)
      case report of
        Active -> S.writeTVar (closeReport session) (Draining (usageSummary rt peer st))
        _ -> pure ()
      writeTVar
        (runtimeFacts rt)
        st
          { sessions = Map.delete peer (sessions st)
          , ledger = L.removePeer peer (ledger st)
          }
      W.notifyReadiness (runtimeReady rt)
      pure True

workOf :: LeiosFetchRequest -> L.Work LeiosPoint
workOf (LeiosBlockRequest req) = L.Body (lbrPoint req)
workOf (LeiosBlockTxsRequest (MkLeiosBlockTxsRequest point (Jobs.MkLeiosJobId i) _)) = L.Job point i

bytesOf :: LeiosFetchRequest -> Word32
bytesOf (LeiosBlockRequest req) = lbrOfferedSize req
bytesOf (LeiosBlockTxsRequest (MkLeiosBlockTxsRequest _ _ (Jobs.MkLeiosJob _ bytes _))) = bytes

-- | A single healthy owner, including one still waiting to dispatch, suffices
-- to withhold further copies. A blocked peer strands its entire FIFO.
workEligible :: Ord peer => L.Work LeiosPoint -> RuntimeState m peer -> Bool
workEligible = eligibleExcept Nothing

-- | At dispatch ignore the command's own reservation. The original peer
-- may have resumed since a hedge was queued. Conversely, a replacement
-- may now cover an unsent follower at the stalled peer.
eligibleExcept :: Ord peer => Maybe peer -> L.Work LeiosPoint -> RuntimeState m peer -> Bool
eligibleExcept self work st =
  not (preparing work st)
    && all stalled (L.ownersOf work (ledger st))
 where
  stalled peer = Just peer == self || maybe False blocked (Map.lookup peer (sessions st))

enqueueRequest ::
  (IOLike m, Ord peer) =>
  Client m peer ->
  Time ->
  LeiosFetchRequest ->
  STM m (Either AdmissionRejection (L.AttemptKey peer))
enqueueRequest client now req = fmap commandKey <$> enqueueCommand client now req

-- | The decision loop traces the same immutable budget it queued.
enqueueCommand ::
  (IOLike m, Ord peer) =>
  Client m peer -> Time -> LeiosFetchRequest -> STM m (Either AdmissionRejection (Command peer))
enqueueCommand client@Client{clientRuntime = rt, clientPeer = peer} now req = do
  st <- readTVar (runtimeFacts rt)
  case liveSession client st of
    Nothing -> pure (Left SourceClosed)
    Just session
      | blocked session -> pure (Left SourceBlocked)
      | LeiosBlockTxsRequest{} <- req, bytes > maxLeiosTxsRequestBytesSize -> pure (Left ProtocolInvalid)
      | not (workEligible work st) -> pure (Left WorkIneligible)
      | otherwise -> do
          when (nextOrdinal session == maxBound) (throwSTM OrdinalExhausted)
          let key = L.AttemptKey peer (invocation session) (nextOrdinal session)
          case L.reserve cfg (bigLedger session) key (L.Lease work bytes) (ledger st) of
            Left reason -> pure (Left (ReservationRejected reason))
            Right leased -> do
              sample <- connectionRtt session
              inputs <- either (throwSTM . InvalidConfig) pure (T.snapshot cfg now sample bytes)
              writeTVar
                (runtimeFacts rt)
                st
                  { sessions = Map.insert peer session{nextOrdinal = nextOrdinal session + 1} (sessions st)
                  , ledger = leased
                  }
              let !command = Command key req inputs
              writeTQueue (queued session) command
              pure (Right command)
 where
  cfg = runtimeConfig rt
  work = workOf req
  bytes = bytesOf req

takeRequest :: IOLike m => Client m peer -> STM m (Command peer)
takeRequest = readTQueue . clientQueue

-- | Called once on a dequeued command, immediately before yielding it.
-- Recheck ownership and release any redundant copy in the same transaction.
-- Two responsive clients cannot both discard their copies in favour of
-- each other, since the second sees the first release.
commitRequest :: (IOLike m, Ord peer) => Client m peer -> Command peer -> Bool -> STM m Bool
commitRequest client@Client{clientRuntime = rt, clientPeer = peer} (Command key req budget) wanted = do
  st <- readTVar (runtimeFacts rt)
  case liveSession client st of
    Just session
      | Map.member key (L.leases (ledger st)) ->
          if wanted && eligibleExcept (Just peer) work st
            then do
              let !wire = Wire key work (bytesOf req) (Left budget)
                  next = session{wireQueue = wireQueue session |> wire, sending = Just wire}
              writeTVar (runtimeFacts rt) st{sessions = Map.insert peer next (sessions st)}
              pure True
            else do
              writeTVar (runtimeFacts rt) st{ledger = snd (L.release key (ledger st))}
              W.notifyReadiness (runtimeReady rt)
              pure False
    _ -> pure False
 where
  work = workOf req

-- Return whether the change can affect scheduling. Finishing the trace
-- of an already settled send does not require another decision.
updateSession ::
  (IOLike m, Ord peer) =>
  Client m peer -> (Session m peer -> Maybe (Session m peer, Bool)) -> STM m ()
updateSession client@Client{clientRuntime = rt, clientPeer = peer} change = do
  st <- readTVar (runtimeFacts rt)
  case liveSession client st >>= change of
    Nothing -> pure ()
    Just (session, wake) -> do
      writeTVar (runtimeFacts rt) st{sessions = Map.insert peer session (sessions st)}
      when wake $ W.notifyReadiness (runtimeReady rt)

-- | A sender finishes one yield before starting another. Its send-return
-- observation therefore belongs to the last entry. A fast reply may already
-- have removed that entry, in which case there is nothing left to time.
observeSend :: (IOLike m, Ord peer) => Client m peer -> Time -> STM m ()
observeSend client at = updateSession client $ \session -> case wireQueue session of
  earlier :|> Wire key work bytes (Left budget) ->
    let continuous = case receiving session of
          Handling{} -> Seq.length earlier > 1
          _ -> not (Seq.null earlier)
        !clock = T.sent at continuous budget
     in Just (session{wireQueue = earlier |> Wire key work bytes (Right clock), sending = Nothing}, True)
  _ | Just _ <- sending session -> Just (session{sending = Nothing}, False)
  _ -> Nothing

-- | Suppress new expiries while the decoder holds input. On a further read
-- the original absolute deadline applies again, even after a slow trickle.
decoding :: (IOLike m, Ord peer) => Client m peer -> Bool -> STM m ()
decoding client active = updateSession client $ \session ->
  let phase = if active then Decoding else AwaitingInput
   in if phase == receiving session then Nothing else Just (session{receiving = phase}, True)

completeWire :: (IOLike m, Ord peer) => Client m peer -> Bool -> STM m ()
completeWire client trailing = updateSession client $ \session ->
  Just (session{receiving = Handling trailing, blocked = False}, True)

-- | The typed protocol runs the reply handlers in FIFO order. Keep the lease
-- until this handler returns. The next reply cannot be late during local IO.
finishHandler :: (IOLike m, Ord peer) => Client m peer -> L.AttemptKey peer -> Time -> STM m ()
finishHandler client@Client{clientRuntime = rt, clientPeer = peer} key !at = do
  st <- readTVar (runtimeFacts rt)
  case liveSession client st of
    Just session
      | Wire actual _ _ _ :<| rest <- wireQueue session
      , key == actual -> do
          let phase = if receiving session == Handling True then Decoding else AwaitingInput
              next = session{wireQueue = rest, receiving = phase, receiverReady = Just at, blocked = False}
          writeTVar
            (runtimeFacts rt)
            st
              { sessions = Map.insert peer next (sessions st)
              , ledger = snd (L.release key (ledger st))
              }
          W.notifyReadiness (runtimeReady rt)
    _ -> pure ()

preparing :: L.Work LeiosPoint -> RuntimeState m peer -> Bool
preparing (L.Body point) st = Set.member point (pendingBodies st)
preparing L.Job{} _ = False

-- | Claim and enqueue a validated body in the same transaction.
claimBody :: IOLike m => Runtime m peer -> LeiosPoint -> STM m Bool
claimBody rt point = do
  st <- readTVar (runtimeFacts rt)
  if Set.member point (pendingBodies st)
    then pure False
    else True <$ writeTVar (runtimeFacts rt) st{pendingBodies = Set.insert point (pendingBodies st)}

releaseBody :: IOLike m => Runtime m peer -> LeiosPoint -> STM m ()
releaseBody rt point = do
  st <- readTVar (runtimeFacts rt)
  writeTVar (runtimeFacts rt) st{pendingBodies = Set.delete point (pendingBodies st)}
  W.notifyReadiness (runtimeReady rt)

headDeadline :: Session m peer -> Maybe Time
headDeadline session
  | not (blocked session)
  , AwaitingInput <- receiving session
  , Wire _ _ _ (Right clock) :<| _ <- wireQueue session =
      Just (T.deadline (receiverReady session) clock)
  | otherwise = Nothing

nextDeadline :: RuntimeState m peer -> Maybe Time
nextDeadline st = case mapMaybe headDeadline (Map.elems (sessions st)) of
  [] -> Nothing
  times -> Just (minimum times)

-- | Re-read the head and its absolute deadline after any wakeup. An early
-- timer or a reply that beat this pass must not cause a hedge.
expireHeads ::
  Ord peer => Time -> (L.Work LeiosPoint -> Bool) -> RuntimeState m peer -> RuntimeState m peer
expireHeads now needed st = st{sessions = Map.map expireOne (sessions st)}
 where
  expireOne session
    | Just limit <- headDeadline session
    , now >= limit =
        session{blocked = True, closurePenalty = penalty session}
    | otherwise = session

  -- Only a still-needed TX at the head can hurt this peer's rank.
  -- Its blocked followers and body requests carry no penalty. Recovery
  -- clears the blockage immediately, leaving the penalty to age.
  penalty session
    | Wire _ work@L.Job{} _ _ :<| _ <- wireQueue session
    , needed work
    , not (handling work) =
        P.chargePenalty now (closurePenalty session)
    | otherwise = closurePenalty session

  -- A received copy can already be in a local write, with settlement
  -- still waiting for the outstanding-state lock.
  handling work =
    any busy (L.ownersOf work (ledger st))
   where
    busy peer = case Map.lookup peer (sessions st) of
      Just Session{receiving = Handling{}, wireQueue = Wire _ current _ _ :<| _} -> current == work
      _ -> False
