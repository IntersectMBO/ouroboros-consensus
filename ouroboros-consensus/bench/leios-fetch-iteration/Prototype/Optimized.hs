{-# LANGUAGE DataKinds #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -ffull-laziness -fcse #-}
module Prototype.Optimized (assignRequestsObserved, ClosureOfferTimeLookup, orderedClosureSources) where
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision hiding
  (assignRequestsObserved, ClosureOfferTimeLookup, orderedClosureSources)
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Monad (foldM, forM, when)
import qualified Data.Foldable as F
import qualified Data.IntMap.NonEmpty as NEIntMap
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.IntSet.NonEmpty (NEIntSet)
import qualified Data.IntSet.NonEmpty as NEIntSet
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..), maybeToStrictMaybe)
import Data.Ord (Down (..))
import Data.Word (Word64)
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime)
import Ouroboros.Consensus.Forecast (OutsideForecastRange)
import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , ElectionId (..)
  , EndorserBlockHash
  , LeiosEbByteSizes
  , LeiosPoint (..)
  , SizeRole (..)
  , TxHash
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Coverage (Coverage)
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.PeerPenalty as P
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Request
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Timing as T
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Util.IOLike (IOLike, Time, atomically, readTVar)
import System.Random (StdGen)

-- | A refusal can stop one kind of assignment or the whole original source.
-- These stops live only for one planning pass; they reserve no extra credit
-- and do not change a peer's failure evidence.
data AssignmentStop
  = StopSource
  | StopBodies
  | StopTransactions !(L.Work LeiosPoint)

-- | Assignment kinds deferred for one original peer invocation in this pass.
data SourceStops = SourceStops
  { sourceStopped :: !Bool
  -- ^ Closed/blocked sources and shared command exhaustion defer both kinds.
  , bodyStopped :: !Bool
  -- ^ Body-count pressure leaves TX admission available.
  , transactionBarrier :: !(StrictMaybe (L.Work LeiosPoint))
  -- ^ Earlier eligible work waiting for TX credit; bodies remain available.
  }

emptySourceStops :: SourceStops
emptySourceStops = SourceStops False False SNothing

-- | Only a relevant, otherwise eligible job that could fit an empty source
-- protects its place in priority order. Invalid/unfit or individually ineligible
-- work must not prevent unrelated candidates from using that source.
assignmentStop :: L.Work LeiosPoint -> R.AdmissionRejection -> Maybe AssignmentStop
assignmentStop work = \case
  R.SourceClosed -> Just StopSource
  R.SourceBlocked -> Just StopSource
  R.ReservationRejected L.RequestCountLimit -> Just StopSource
  R.ReservationRejected L.BodyCountLimit -> Just StopBodies
  R.ReservationRejected L.TransactionCreditLimit -> Just (StopTransactions work)
  _ -> Nothing

-- | Admit and publish whole immutable jobs under the coordinator/removal lock.
-- STM reservation rechecks progressive eligibility; rejected speculative picks
-- never enter the shared pool. Return detached observations for the caller
-- to emit after releasing the lock. Physical credit belongs to the runtime.
assignRequestsObserved ::
  (IOLike m, Ord peer) =>
  Bool ->
  R.Runtime m peer ->
  Time ->
  (SlotNo -> Either OutsideForecastRange (LeiosEbByteSizes SizeLimit)) ->
  Maybe (SlotNo, Word64) ->
  ClosureOfferTimeLookup peer ->
  Map.Map peer (Map.Map LeiosPoint PeerOffer) ->
  LeiosOutstanding peer ->
  m (LeiosOutstanding peer, [A.Observation peer])
assignRequestsObserved filterCompleted rt now forecast horizon times offers outstanding = do
  clients <- atomically (R.sessions <$> readTVar (R.runtimeFacts rt))
  (out, backwards, limits, stops) <-
    foldM
      (visitPoint clients)
      (outstanding, [], Map.empty, Map.empty)
      (orderedOffers horizon filterCompleted outstanding)
  -- Aggregate once across all EBs before publishing each peer's pressure state.
  -- A barrier taken by another source can leave this source with usable credit.
  -- Notify once only when such a barrier changed eligibility, so an unchanged
  -- no-progress pass cannot continually wake itself.
  changes <- atomically $ do
    facts <- readTVar (R.runtimeFacts rt)
    let reconsider ((peer, generation), stopped) =
          case (Map.lookup peer (R.sessions facts), transactionBarrier stopped) of
            (Just session, SJust work)
              | R.invocation session == generation ->
                  not (workStillNeeded work out && R.workEligible work facts)
            _ -> False
    when (any reconsider (Map.toList stops)) (W.notifyReadiness (R.runtimeReady rt))
    forM (Map.keys clients) $ \peer ->
      A.pressureChange rt peer (Map.findWithDefault [] peer limits)
  pure (out, reverse backwards ++ concat changes)
 where
  visitPoint clients state@(out, _, _, _) (point, _)
    | not (isFocusedPoint point out) = pure state
    | otherwise = case Map.lookup point (ebState out) of
        Just (MkEbState _ NoBody) ->
          foldM
            (visitSource point)
            state
            [(peer, session, SNothing) | (peer, session) <- Map.toAscList clients]
        Just (MkEbState _ (BodyAcquired pool))
          | not (Jobs.nullJobPool pool) ->
              foldM
                (visitSource point)
                state
                [ ( peer
                  , session
                  , SJust $
                      FetchSelection now score $
                        maybeToStrictMaybe (times peer point)
                  )
                | (peer, score) <-
                    orderedClosureSources point (Map.map (R.closureScore now) clients) times offers
                , Just session <- [Map.lookup peer clients]
                ]
        _ -> pure state
  visitSource point state@(out, reports, limits, stops) (peer, session, selected)
    | sourceStopped stopped = pure state
    | otherwise = case Map.lookup peer offers >>= Map.lookup point of
        Nothing -> pure state
        Just offer -> case Map.lookup point (ebState out) of
          Just (MkEbState _ NoBody)
            | not (bodyStopped stopped)
            , Just size <- bodySize (poOffered offer)
            , Just trusted <- bounds point offer -> do
                let req = LeiosBlockRequest (MkLeiosBlockRequest point size trusted)
                (result, events, pressure) <- admitObserved client now SNothing req
                let stop = either (assignmentStop (R.workOf req)) (const Nothing) result
                pure
                  ( out
                  , reverse events ++ reports
                  , Map.insertWith (++) peer pressure limits
                  , rememberStop client stop stops
                  )
          Just (MkEbState _ BodyAcquired{})
            | SNothing <- transactionBarrier stopped
            , SJust evidence <- selected
            , hasClosure (poOffered offer) -> do
                (updated, events, pressure, stop) <- assignJobs client now evidence point out
                pure
                  ( updated
                  , reverse events ++ reports
                  , Map.insertWith (++) peer pressure limits
                  , rememberStop client stop stops
                  )
          _ -> pure state
   where
    client = R.Client rt peer (R.invocation session)
    stopped = Map.findWithDefault emptySourceStops (peer, R.invocation session) stops
  rememberStop _ Nothing stops = stops
  rememberStop client (Just stop) stops =
    let key = (R.clientPeer client, R.clientInvocation client)
        old = Map.findWithDefault emptySourceStops key stops
        updated = case stop of
          StopSource -> old{sourceStopped = True}
          StopBodies -> old{bodyStopped = True}
          StopTransactions work -> old{transactionBarrier = SJust work}
     in Map.insert key updated stops
  hasClosure OfferedBody{} = False
  hasClosure _ = True
  bodySize (OfferedBody n) = Just n
  bodySize (OfferedBodyAndClosure n) = Just n
  bodySize OfferedClosure = Nothing
  bounds point offer = case poEbBounds offer of
    SJust trusted -> Just trusted
    SNothing -> either (const Nothing) Just (forecast (pointSlotNo point))

orderedOffers :: Maybe (SlotNo, Word64) -> Bool -> LeiosOutstanding peer -> [(LeiosPoint, EbState)]
orderedOffers horizon filterCompleted outstanding = certified ++ high ++ low
 where
  (certified, high, low) =
    fetchPriorityTiers
      horizon
      [ (point, focus, (point, offer))
      | (point, offer) <- Map.toAscList (ebState outstanding)
      , SJust focus <- [pointFocus point outstanding]
      , not filterCompleted || needsFetch offer
      ]

-- | A complete candidate is checked again inside the reservation transaction.
-- Only otherwise-eligible work contributes to the current pressure bits.
admitObserved ::
  (IOLike m, Ord peer) =>
  R.Client m peer ->
  Time ->
  StrictMaybe FetchSelection ->
  LeiosFetchRequest ->
  m (Either R.AdmissionRejection (L.AttemptKey peer), [A.Observation peer], [FetchLimit])
admitObserved client now selected req = atomically $ do
  let rt = R.clientRuntime client
  before <- readTVar (R.runtimeFacts rt)
  result <- R.enqueueRequest client now req
  case result of
    Right identity -> do
      events <- A.admitted rt now selected identity
      after <- readTVar (R.runtimeFacts rt)
      let owners = R.workOwners (R.workOf req) before
          -- Any blocked follower makes this a follower rescue; otherwise all
          -- existing copies expired as heads. This describes the owner set,
          -- without inventing a timestamped history for the last trigger.
          cause =
            if null owners
              then Nothing
              else
                Just $
                  if all
                    (\owner -> maybe False (T.clockFired . R.attemptClock) (Map.lookup owner (R.attempts before)))
                    owners
                    then FetchOwnHeadExpiry
                    else FetchBlockedFollower
          extra = case (cause, Map.lookup identity (R.attempts after)) of
            (Just why, Just attempt) ->
              [A.Routine identity (FetchHedgeOpened (A.requestSummary identity attempt) why)]
            _ -> []
      let !detached = A.forceObservations (events ++ extra)
      pure (result, detached, [])
    Left reason -> pure (result, [], admissionPressure reason)

-- | Project the actual reservation refusal, without rechecking a second
-- snapshot or maintaining a competing count/byte admission rule.
admissionPressure :: R.AdmissionRejection -> [FetchLimit]
admissionPressure (R.ReservationRejected reason) = case reason of
  L.RequestCountLimit -> [FetchCommandCount]
  L.BodyCountLimit -> [FetchBodyCount]
  L.TransactionCreditLimit -> [FetchTransactionCredit]
  _ -> []
admissionPressure _ = []

-- | Preserve least multiplicity within a pool. Individual refusals skip only
-- that candidate. A temporary credit/source limit ends this scan, preserving
-- unspent credit for the priority barrier. Rejected speculative picks are never
-- published, and the caller carries the stop across later EBs in this pass.
assignJobs ::
  (IOLike m, Ord peer) =>
  R.Client m peer ->
  Time ->
  FetchSelection ->
  LeiosPoint ->
  LeiosOutstanding peer ->
  m (LeiosOutstanding peer, [A.Observation peer], [FetchLimit], Maybe AssignmentStop)
assignJobs client now selected point outstanding = case Map.lookup point (ebState outstanding) of
  Just (MkEbState onset (BodyAcquired pool)) -> go onset initialExcluded pool (leiosFetchPrng outstanding) outstanding [] []
  _ -> pure (outstanding, [], [], Nothing)
 where
  peer = R.clientPeer client
  initialExcluded =
    maybe IntSet.empty NEIntSet.toSet $
      Map.lookup peer (requestedJobsPerPeer outstanding) >>= Map.lookup point
  go onset excluded pool prng out reports limits =
    case Jobs.pickLeastRequestedJobExcept prng excluded pool of
      Nothing -> pure (out{leiosFetchPrng = prng}, reverse reports, limits, Nothing)
      Just (Jobs.MkLeiosJobId i, job, nextPool, nextPrng) -> do
        let work = L.Job point i
            req = LeiosBlockTxsRequest (MkLeiosBlockTxsRequest point (NEIntMap.singleton i job))
        -- One authoritative admission decides source-wide stops as well as
        -- individual eligibility; a stale prefilter must not hide a blocked peer.
        (key, events, pressure) <- admitObserved client now (SJust selected) req
        case key of
          Left reason -> case assignmentStop work reason of
            Just stop ->
              pure
                ( out{leiosFetchPrng = nextPrng}
                , reverse reports ++ events
                , pressure ++ limits
                , Just stop
                )
            Nothing ->
              go
                onset
                (IntSet.insert i excluded)
                pool
                nextPrng
                out
                (F.foldl' (flip (:)) reports events)
                (pressure ++ limits)
          Right _ ->
            let updated =
                  out
                    { ebState = Map.insert point (MkEbState onset (BodyAcquired nextPool)) (ebState out)
                    , requestedJobsPerPeer =
                        Map.insertWith
                          (Map.unionWith NEIntSet.union)
                          peer
                          (Map.singleton point (NEIntSet.singleton i))
                          (requestedJobsPerPeer out)
                    , leiosFetchPrng = nextPrng
                    }
             in go
                  onset
                  (IntSet.insert i excluded)
                  nextPool
                  nextPrng
                  updated
                  (F.foldl' (flip (:)) reports events)
                  (pressure ++ limits)

-- | First full-closure arrivals, independently scoped to each live registration.
-- Missing metadata remains eligible and ranks after known times at equal score.
type ClosureOfferTimeLookup peer = peer -> LeiosPoint -> Maybe Time

-- | Rank eligible closure sources by aged stall evidence, then this EB's first
-- closure offer, then original registration identity. Body-only announcements
-- cannot lend their earlier timestamp to a later closure offer.
orderedClosureSources ::
  Ord peer =>
  LeiosPoint ->
  Map peer P.Score ->
  ClosureOfferTimeLookup peer ->
  Map peer (Map LeiosPoint PeerOffer) ->
  [(peer, P.Score)]
orderedClosureSources point scores times offers =
  [ (peer, score)
  | (score, _, peer) <- sortOn (\(score, at, peer) -> (score, at == Nothing, at, peer)) candidates
  ]
 where
  candidates =
    [ (score, times peer point, peer)
    | (peer, score) <- Map.toAscList scores
    , Just offer <- [Map.lookup peer offers >>= Map.lookup point]
    , case poOffered offer of OfferedBody{} -> False; _ -> True
    ]

-- A temporary planning view. Retain the complete outstanding state itself.
needsFetch :: EbState -> Bool
needsFetch (MkEbState _ state) = case state of
  NoBody -> True
  BodyAcquired pool -> not (Jobs.nullJobPool pool)
  ReceivingFromForge{} -> False
