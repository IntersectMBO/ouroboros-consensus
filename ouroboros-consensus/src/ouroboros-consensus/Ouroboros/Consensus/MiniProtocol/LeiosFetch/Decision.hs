{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}

-- | Focus and acquisition state shared by LeiosFetch clients, and assignment
-- of their offers to requests.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
  ( -- * Requests
    LeiosFetchRequest (..)
  , LeiosBlockRequest (..)
  , LeiosBlockTxsRequest (..)

    -- * Offers
  , OfferedHalves (..)
  , PeerOffer (..)
  , PeerOffers (..)
  , emptyPeerOffers
  , prunePeerOffers
  , recordOfferAt
  , workStillNeeded
  , assignRequests
  , assignRequestsObserved
  , orderedClosureSources

    -- * Outstanding state
  , LeiosOutstanding (..)
  , ElectionFocus (..)
  , EbState (..)
  , EbFetchState (..)
  , ebStateOnset
  , emptyLeiosOutstanding
  , initializeLeiosOutstanding
  , newLeiosJobPool
  , acquireEbBody
  , holdForgedEb
  , recordReferencedPoint
  , focusElectionIfUnfocused
  , focusCertifiedEb
  , trackCertifiedEb
  , focusElection
  , isFocusedPoint
  , pointFocus
  , pruneOutstandingToImmTip

    -- * Settled requests
  , removePeerFromOutstanding
  , unpickTxRequest
  , completeTxRequest

    -- * Deciding
  , LeiosFetchStaticEnv (..)
  , defaultLeiosFetchStaticEnv
  , fetchPriorityTiers
  ) where

import Cardano.Slotting.Slot (SlotNo (..))
import Control.Monad (foldM, unless, when)
import qualified Data.Foldable as F
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.IntSet.NonEmpty (NEIntSet)
import qualified Data.IntSet.NonEmpty as NEIntSet
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Ord (Down (..))
import Data.Word (Word64)
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime)
import Ouroboros.Consensus.Forecast (OutsideForecastRange)
import Ouroboros.Consensus.Leios.Acquisitions (LeiosAcquisition (..))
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
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace (FetchSelection (..))
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Util.IOLike (IOLike, Time, atomically, readTVar)
import System.Random (StdGen)

{-------------------------------------------------------------------------------
  Offers
-------------------------------------------------------------------------------}

-- | Which halves of an endorser block one peer has offered at one point. A peer
-- that offered neither has no offer there.
--
-- The two LeiosNotify offers are independent messages: either can arrive
-- first, or alone. A CertRB roll-forward makes both at once.
--
-- The body size is the peer's claim. It determines the patience for that
-- request and is checked against the actual reply. The closure jobs get
-- their sizes from the body once acquired.
--
-- Offering one point twice costs the peer its connection, but one hash at two
-- /points/ does not: those are separate entries, each needing its own
-- announcement, and nothing here arbitrates between the sizes they name.
--
-- TODO disconnect a peer that ever offers one 'EndorserBlockHash' at two
-- sizes, whichever messages the two arrived on. That is proof it is lying, and
-- today we keep both and carry on.
data OfferedHalves
  = -- | The body, at this size
    OfferedBody !BytesSize
  | -- | The closure
    OfferedClosure
  | -- | Both, the body at this size
    OfferedBodyAndClosure !BytesSize
  deriving (Eq, Show)

-- | Combine both halves, preferring the left body size on a conflict.
instance Semigroup OfferedHalves where
  OfferedBody size <> OfferedBody _ = OfferedBody size
  OfferedBody size <> OfferedClosure = OfferedBodyAndClosure size
  OfferedBody size <> OfferedBodyAndClosure _ = OfferedBodyAndClosure size
  OfferedClosure <> OfferedBody size = OfferedBodyAndClosure size
  OfferedClosure <> OfferedClosure = OfferedClosure
  OfferedClosure <> OfferedBodyAndClosure size = OfferedBodyAndClosure size
  OfferedBodyAndClosure size <> OfferedBody _ = OfferedBodyAndClosure size
  OfferedBodyAndClosure size <> OfferedClosure = OfferedBodyAndClosure size
  OfferedBodyAndClosure size <> OfferedBodyAndClosure _ = OfferedBodyAndClosure size

-- | What one peer has offered for one endorser block point.
data PeerOffer = MkPeerOffer
  { poEbBounds :: !(StrictMaybe (LeiosEbByteSizes SizeLimit))
  -- ^ The ledger's bounds on this offered EB. It's 'SNothing' if
  -- the offer arrived via LeiosNotify, and 'SJust' if it arrived via ChainSync.
  --
  -- The decision logic uses forecasting in the 'SNothing' case. We avoid
  -- forecasting in the ChainSync case so that the Leios Recovery Path can
  -- handle sparse chains.
  , poOffered :: !OfferedHalves
  }
  deriving (Eq, Show)

instance Semigroup PeerOffer where
  MkPeerOffer b1 o1 <> MkPeerOffer b2 o2 =
    MkPeerOffer (pickBounds b1 b2) (o1 <> o2)
   where
    pickBounds SNothing y = y
    pickBounds x@SJust{} _ = x

{-------------------------------------------------------------------------------
  Outstanding state
-------------------------------------------------------------------------------}

-- | Elections, acquisition progress and logical job picks, protected by
-- the outstanding-state lock. 'R.Runtime' tracks physical requests, which
-- can still occupy the wire after another copy has completed a job.
data LeiosOutstanding peer = MkLeiosOutstanding
  { ebState :: !(Map LeiosPoint EbState)
  -- ^ Per-point state for every endorser block point this node is tracking.
  -- Four things add an entry: the announcement that takes an election's
  -- focus, the node's own forge ('holdForgedEb'), a verified certificate
  -- ('trackCertifiedEb'), and the start-up seeding
  -- ('initializeLeiosOutstanding') of the endorser blocks whose closures the
  -- LeiosDb already holds (merely to avoid refetching them). An offer never
  -- does, and is only ever acted on for a point already here.
  --
  -- Each point is fetched on its own, even when another point names the same
  -- endorser block, so the ledger's bounds an entry is held to never change:
  -- they are those of its slot.
  , elFocus :: !(Map ElectionId ElectionFocus)
  -- ^ The endorser block each election is fetching.
  --
  -- Two activities decide it. Processing an announcement focuses an election
  -- that has no focus yet, and nothing more ('focusElectionIfUnfocused').
  -- Processing a certificate overrides whatever is there ('focusCertifiedEb')
  -- --- the CertRB itself, when its certificate is verified, not its header,
  -- which only records an offer.
  -- Pruning is the only other writer, and it just drops the elections below
  -- the immutable tip.
  --
  -- A point is focused when an election in its slot is fetching its endorser
  -- block ('isFocusedPoint'). Unless a point is focused, the decision logic
  -- asks no peer for anything about it: neither its body nor any of its
  -- closure's jobs, since this is what filters a peer's offers before either is
  -- considered. A body we already hold stays held and its job pool stays as it
  -- is, so an election that focuses it later resumes rather than restarts.
  , outstandingPrunedSlot :: !SlotNo
  -- ^ The slot this whole 'LeiosOutstanding' has most recently been pruned up
  -- to: 'pruneOutstandingToImmTip' moves it in the same record it prunes
  -- 'ebState' and 'elFocus' in, so it says how far both of them have got.
  --
  -- Used to robustly prevent re-inserting what has already been pruned out.
  , requestedJobsPerPeer :: !(Map peer (Map LeiosPoint NEIntSet))
  -- ^ Picks by peer and point, including queued jobs. Used to return
  -- picks on disconnect and to skip covered jobs during assignment.
  -- A pick can outlive its job if another copy completes first.
  , closureCoverage :: !(Map LeiosPoint Coverage)
  -- ^ Trace counters for incomplete closures. Drop on completion or pruning.
  , leiosFetchPrng :: !StdGen
  -- ^ The LeiosFetch decision loop's own PRNG, threaded through each iteration.
  -- Used to shuffle which job is drawn when assigning tx-closure work to a peer
  -- (a uniform pick within the least-requested multiplicity bucket), so job ids
  -- aren't consumed in a fixed order. Seeded once at start-up.
  }

-- | Seed the decision loop's PRNG and reject points strictly before the
-- initial immutable tip, as in 'pruneOutstandingToImmTip'.
emptyLeiosOutstanding :: StdGen -> SlotNo -> LeiosOutstanding peer
emptyLeiosOutstanding prng prunedSlot =
  MkLeiosOutstanding
    { ebState = Map.empty
    , elFocus = Map.empty
    , outstandingPrunedSlot = prunedSlot
    , requestedJobsPerPeer = Map.empty
    , closureCoverage = Map.empty
    , leiosFetchPrng = prng
    }

-- | How an election came to fetch its endorser block. A verified certificate
-- can mark an already-focused hash as 'CertifiedFocus' without changing its
-- acquisition state.
--
-- Certified focuses take the highest fetch priority, oldest first, regardless
-- of the voting horizon.
data ElectionFocus
  = AnnouncedFocus !EndorserBlockHash
  | CertifiedFocus !EndorserBlockHash
  deriving (Eq, Show)

-- | Per-point state tracked in 'ebState'
data EbState
  = MkEbState
      -- | The wall-clock onset of the point's slot, if known. The acquisition
      -- traces subtract it from the arrival time, so they say how long after
      -- this point was announced we got it. It is 'SNothing' when nothing
      -- supplied an onset, as for a verified certificate or the start-up
      -- seeding.
      !(StrictMaybe RelativeTime)
      -- | The current progress of fetching it
      !EbFetchState
  deriving (Eq, Show)

-- | Whether we hold an EB's body.
data EbFetchState
  = -- | No body has settled yet. 'R.pendingBodies' covers validated
    -- bodies that are queued or being processed by a worker.
    NoBody
  | -- | The job pool: the jobs whose txs are not yet durably written.
    --
    -- A body too big for the point's bounds is held with an empty pool too. It
    -- is never written, and nothing more is fetched or emitted for it at this
    -- point.
    --
    -- The body itself is /not/ retained -- it lives in the LeiosDb, and each job
    -- carries a 'Jobs.JobCommitment' sufficient to validate its response.
    -- Retaining up to ~10k bodies (each up to ~600 kB) would cost gigabytes.
    --
    -- TODO the 'Jobs.LeiosJobPool' could be an 'MVar m LeiosJobPool' for per-EB
    -- locking, at the cost of an 'm' parameter on
    -- EbFetchState\/EbState\/LeiosOutstanding and a monadic body-acquire;
    -- deferred.
    BodyAcquired !Jobs.LeiosJobPool
  deriving (Eq, Show)

-- | The recorded onset of the point's slot, if any (see 'MkEbState'); the
-- arrival handlers use it to report the EB's age on arrival.
ebStateOnset :: EbState -> StrictMaybe RelativeTime
ebStateOnset (MkEbState onset _fetchState) = onset

-- | A pool of jobs to fetch these missing txs of an EB's closure, given as in
-- 'Jobs.mkJobPool'.
newLeiosJobPool ::
  LeiosFetchStaticEnv ->
  IntMap.IntMap (TxHash, BytesSize) ->
  Jobs.LeiosJobPool
newLeiosJobPool env = Jobs.mkJobPool (maxJobBytesSize env) (maxJobTxCount env)

-- | Record the remaining work after a body write, or an empty pool for a
-- definitively invalid body.
acquireEbBody ::
  LeiosPoint ->
  Jobs.LeiosJobPool ->
  LeiosOutstanding peer ->
  LeiosOutstanding peer
acquireEbBody point jobPool =
  alterEbState point $ \case
    -- Pruned before the write landed (we could not have requested it
    -- without an announcement, and that was since evicted): ignore.
    Nothing -> Nothing
    Just st@(MkEbState onset fetchState) -> case fetchState of
      NoBody -> Just $ MkEbState onset (BodyAcquired jobPool)
      -- Already acquired -- e.g. a concurrent redundant delivery landed
      -- first; keep the existing pool rather than clobbering it.
      BodyAcquired{} -> Just st

-- | The node's own forge produced the endorser block of this hash in this
-- election, and its body and closure have been written, so hold it with no job
-- left, and focus the election on it unless another endorser block took the
-- focus first. Also returns the acquisitions not yet emitted at its point.
--
-- A pending forge write has no scheduling claim. The node can still
-- fetch the same point from a peer before that write settles.
holdForgedEb ::
  ElectionId ->
  EndorserBlockHash ->
  -- | the size of the body
  BytesSize ->
  LeiosOutstanding peer ->
  (LeiosOutstanding peer, [LeiosAcquisition])
holdForgedEb elId ebHash size outstanding
  | electionSlot elId < outstandingPrunedSlot outstanding = (outstanding, [])
  | otherwise =
      ( focusElectionIfUnfocused elId ebHash $
          alterEbState point (\_ -> Just $ MkEbState onset (BodyAcquired Jobs.emptyJobPool)) outstanding
      , acquired
      )
 where
  point = MkLeiosPoint (electionSlot elId) ebHash
  -- A forged endorser block records no onset: its age on arrival says nothing
  -- about diffusion.
  (onset, acquired) = case Map.lookup point (ebState outstanding) of
    Just (MkEbState onset' (BodyAcquired jobPool))
      -- An empty pool means the body and closure were emitted, except for a
      -- body too big for its bounds. Our forge produces no such endorser
      -- block: it fits each one to its slot's bounds. For the closure, that
      -- relies on a tx's measure bounding its bytes, as
      -- prop_dijkstraEbTxSizeBounded checks for Dijkstra.
      | Jobs.nullJobPool jobPool -> (onset', [])
      | otherwise -> (onset', [AcquiredEbTxs point])
    Just (MkEbState onset' NoBody) -> (onset', [AcquiredEb point size, AcquiredEbTxs point])
    Nothing -> (SNothing, [AcquiredEb point size, AcquiredEbTxs point])

-- | Record that this point is referenced --- announced, or named by a verified
-- certificate --- along with its slot's wall-clock onset if known. A
-- reference that carries no onset ('SNothing') never overrides one already
-- recorded.
recordReferencedPoint ::
  LeiosPoint ->
  StrictMaybe RelativeTime ->
  LeiosOutstanding peer ->
  LeiosOutstanding peer
recordReferencedPoint point onset =
  alterEbState point $ \case
    Nothing -> Just $ MkEbState onset NoBody
    Just (MkEbState SNothing fetchState) | SJust{} <- onset -> Just $ MkEbState onset fetchState
    Just st@MkEbState{} -> Just st

-- | Initialize the outstanding state
--
-- Its contents are only @'BodyAcquired' 'Jobs.emptyJobPool'@ for the EBs
-- the LeiosDb already holds /in full/: a complete tx closure whose announcer is
-- no older than the immutable tip. Each is marked 'BodyAcquired' with an empty
-- job pool so we neither re-fetch nor re-process (eg emit 'AcquiredEb') an EB
-- whose closure we already have at start-up time.
--
-- Everything else in the LeiosDb is deliberately ignored here, and it's
-- safe to do so:
--
--   * A merely body-held EB with a /partial/ closure is not seeded: an
--     empty pool would strand its missing txs. Left absent, it is
--     re-derived from a fresh announcement/offer, and the redundant body
--     re-fetch + re-insert is idempotent.
--
--   * Complete closures at or below the immutable tip are already final;
--     they would read as too old anyway, so there is nothing to track.
--
-- The announcements on the initially selected chain are likewise not replayed
-- here, though those blocks never roll forward and so are never announced to
-- us this run. Only two things list an endorser block to fetch --- the
-- announcement that takes an election's focus, and 'focusCertifiedEb' on a
-- verified certificate --- and between them they reach every endorser block we
-- could come to need. A CertRB on the initial chain has its endorser block
-- already, since it could not have been selected otherwise; one that is not on
-- the initial chain is re-fetched if some chain we would select needs it, and
-- verifying its certificate then sets the focus and lists it.
--
-- The per-peer request-tracking fields must start empty regardless: there are
-- no connections yet and nothing is in flight.
initializeLeiosOutstanding ::
  StdGen -> [LeiosPoint] -> SlotNo -> LeiosOutstanding peer
initializeLeiosOutstanding prng points immTipSlot =
  F.foldl' (flip seed1) (emptyLeiosOutstanding prng immTipSlot) points
 where
  -- These points were read back out of the LeiosDb, so the body is durable
  -- already: settle it at once.
  seed1 point =
    acquireEbBody point Jobs.emptyJobPool
      . recordReferencedPoint point SNothing

-- | Make this endorser block the one this election is fetching, unless the
-- election is already fetching one.
--
-- The first announcement we see for an election wins, which is what an honest
-- electee's single announcement gives; only a certificate ('focusCertifiedEb')
-- overrules it.
focusElectionIfUnfocused ::
  ElectionId -> EndorserBlockHash -> LeiosOutstanding peer -> LeiosOutstanding peer
focusElectionIfUnfocused elId ebHash outstanding
  | Map.member elId (elFocus outstanding) = outstanding
  | otherwise = focusElection elId (AnnouncedFocus ebHash) outstanding

-- | A verified certificate moves its election's focus onto the endorser block
-- it names, and marks it as 'CertifiedFocus'.
--
-- The endorser block this names may never have been listed. The announcement
-- that took the election's focus listed its own; this one's may have lost that
-- race, or may never have reached us --- and nothing lists it in the meantime,
-- because an unverified claim must not be able to make us track an endorser
-- block.
--
-- It does nothing for an election older than what has been pruned: its
-- certificate may have been read before the pruning, and focusing it now would
-- track what the pruning dropped.
focusCertifiedEb ::
  ElectionId -> EndorserBlockHash -> LeiosOutstanding peer -> LeiosOutstanding peer
focusCertifiedEb elId ebHash outstanding
  | electionSlot elId < outstandingPrunedSlot outstanding = outstanding
  | otherwise =
      focusElection elId (CertifiedFocus ebHash) $
        trackCertifiedEb (MkLeiosPoint (electionSlot elId) ebHash) outstanding

-- | Start tracking the point named by a verified certificate, unless it is too
-- old. This adds its fetch state; 'focusCertifiedEb' also gives its election
-- a certified focus.
--
-- An 'ebState' entry is what makes a body fetchable at all: the decision logic
-- skips any offer of an endorser block it has no entry for. The announcement
-- this certificate names may have no entry, in two ways. Its announcing block
-- may have been on our selection since start-up, so its header never rolled
-- forward and nothing announced it to us. Or it may have been a second
-- announcement for an election already focused elsewhere, which is
-- deliberately not tracked.
--
-- Already holding the body is not a special case: 'recordReferencedPoint'
-- leaves the fetch state alone, so nothing is re-fetched.
trackCertifiedEb :: LeiosPoint -> LeiosOutstanding peer -> LeiosOutstanding peer
trackCertifiedEb point outstanding
  | pointSlotNo point < outstandingPrunedSlot outstanding = outstanding
  | otherwise = recordReferencedPoint point SNothing outstanding

-- | Make this endorser block the one this election is fetching, whatever it was
-- fetching before.
--
-- Whatever it was fetching stops being asked for, unless another election is
-- also fetching it. Nothing else about that endorser block is disturbed: we
-- keep the body if we acquired it, and we still take whatever was already
-- requested for it, since those bytes are paid for either way.
--
-- NOTE One election, one certified endorser block --- which holds only while
-- enough of the committee's weight is honest, since two valid certificates for
-- one election means the committee equivocated. Should that ever happen, this
-- is last-claim-wins: each certificate moves the focus, so it ends on whichever
-- LeiosFetch learns of last, and the node can be left fetching the endorser
-- block of one fork while the chain it would select needs the other, and it
-- stays stuck there. The recourse is to restart the
-- node and hope the certificates arrive in the other order, since this state is
-- in memory only and the order they come back in is the network's to decide. We
-- deliberately do not spend complexity on that case here, since it requires
-- catastrophically buggy nodes and/or an amount of adversarial stake the
-- protocol itself is not designed to resist.
focusElection ::
  ElectionId -> ElectionFocus -> LeiosOutstanding peer -> LeiosOutstanding peer
focusElection elId focus outstanding = case Map.lookup elId (elFocus outstanding) of
  Just oldFocus | oldFocus == focus -> outstanding
  _ -> outstanding{elFocus = Map.insert elId focus (elFocus outstanding)}

-- | Whether some election is currently fetching this point: one in the point's
-- slot that focuses its endorser block. 'ElectionId' orders slot-first, so the
-- elections of a slot are a range of 'elFocus'. A slot has at most one election
-- per leader of that slot, and rarely has more than one leader, so the range is
-- short.
isFocusedPoint :: LeiosPoint -> LeiosOutstanding peer -> Bool
isFocusedPoint point outstanding = case pointFocus point outstanding of
  SNothing -> False
  SJust{} -> True

-- | The matching focus among the elections of this point's slot.
-- The result is 'CertifiedFocus' if /any/ of the matching focuses are.
pointFocus :: LeiosPoint -> LeiosOutstanding peer -> StrictMaybe ElectionFocus
pointFocus (MkLeiosPoint slot ebHash) =
  Map.foldr match SNothing
    . Map.takeWhileAntitone ((== slot) . electionSlot)
    . Map.dropWhileAntitone ((< slot) . electionSlot)
    . elFocus
 where
  match focus rest = case focus of
    CertifiedFocus h | h == ebHash -> SJust focus
    AnnouncedFocus h | h == ebHash -> case rest of
      SNothing -> SJust focus
      SJust{} -> rest
    _ -> rest

-- | 'Map.alter' a point's 'ebState' entry.
alterEbState ::
  LeiosPoint ->
  (Maybe EbState -> Maybe EbState) ->
  LeiosOutstanding peer ->
  LeiosOutstanding peer
alterEbState point f outstanding =
  outstanding{ebState = Map.alter f point (ebState outstanding)}

-- | Prune 'LeiosOutstanding' to the immutable tip.
--
-- 'LeiosPoint' and 'ElectionId' both order slot-first, so what is below the tip
-- is a prefix of each map, dropped with @dropWhileAntitone@.
--
-- Queued requests are checked again at dispatch. Sent requests keep
-- their reservations until reply or client withdrawal, even after pruning.
pruneOutstandingToImmTip :: SlotNo -> LeiosOutstanding peer -> LeiosOutstanding peer
pruneOutstandingToImmTip immTipSlot outstanding =
  outstanding
    { ebState = Map.dropWhileAntitone ((< immTipSlot) . pointSlotNo) (ebState outstanding)
    , closureCoverage = Map.dropWhileAntitone ((< immTipSlot) . pointSlotNo) (closureCoverage outstanding)
    , elFocus = Map.dropWhileAntitone ((< immTipSlot) . electionSlot) (elFocus outstanding)
    , outstandingPrunedSlot = max (outstandingPrunedSlot outstanding) immTipSlot
    }

{-------------------------------------------------------------------------------
  Settled requests
-------------------------------------------------------------------------------}

-- | Return this peer's picks to the job pools. Closing its client also
-- releases the corresponding reservations in the request ledger.
removePeerFromOutstanding ::
  Ord peer =>
  peer ->
  LeiosOutstanding peer ->
  LeiosOutstanding peer
removePeerFromOutstanding peer o =
  o
    { requestedJobsPerPeer = Map.delete peer (requestedJobsPerPeer o)
    , ebState =
        Map.foldrWithKey
          (\point jobIds -> Map.adjust (releaseJobs jobIds) point)
          (ebState o)
          (Map.findWithDefault Map.empty peer (requestedJobsPerPeer o))
    }
 where
  -- Decrement, in that EB's jobPool, the multiplicity of each job this peer held.
  releaseJobs jobIds (MkEbState onset fetchState) =
    MkEbState onset $ case fetchState of
      NoBody -> NoBody
      BodyAcquired jobPool -> BodyAcquired $! release jobPool
   where
    release jobPool =
      NEIntSet.foldl' (flip $ Jobs.unpickJob . Jobs.MkLeiosJobId) jobPool jobIds

-- | A successful write retires each job for all peers. Their already-sent
-- copies keep their own credit until their replies arrive.
completeTxRequest ::
  Ord peer => peer -> LeiosBlockTxsRequest -> LeiosOutstanding peer -> LeiosOutstanding peer
completeTxRequest = settleTxRequest Jobs.completeJob

-- | Return the pick for a request discarded before dispatch. A departing
-- peer already returned all its picks. Leave any surviving copy alone.
unpickTxRequest ::
  Ord peer => peer -> LeiosBlockTxsRequest -> LeiosOutstanding peer -> LeiosOutstanding peer
unpickTxRequest peer req@(MkLeiosBlockTxsRequest point (Jobs.MkLeiosJobId i) _) out
  | Just held <- Map.lookup peer (requestedJobsPerPeer out) >>= Map.lookup point
  , NEIntSet.member i held =
      settleTxRequest Jobs.unpickJob peer req out
  | otherwise = out

settleTxRequest ::
  Ord peer =>
  (Jobs.LeiosJobId -> Jobs.LeiosJobPool -> Jobs.LeiosJobPool) ->
  peer ->
  LeiosBlockTxsRequest ->
  LeiosOutstanding peer ->
  LeiosOutstanding peer
settleTxRequest settle peer (MkLeiosBlockTxsRequest point jid@(Jobs.MkLeiosJobId i) _) o =
  o
    { ebState = Map.adjust settlePool point (ebState o)
    , requestedJobsPerPeer =
        Map.update (nonEmptyMap . Map.update dropJob point) peer (requestedJobsPerPeer o)
    }
 where
  settlePool (MkEbState onset (BodyAcquired pool)) =
    MkEbState onset (BodyAcquired $! settle jid pool)
  settlePool state = state

  dropJob = NEIntSet.nonEmptySet . IntSet.delete i . NEIntSet.toSet
  nonEmptyMap m = if Map.null m then Nothing else Just m

{-------------------------------------------------------------------------------
  Deciding
-------------------------------------------------------------------------------}

-- | Prioritize focused points before choosing their sources.
--
-- Verified certificates put their points in the highest-priority tier,
-- oldest first: ChainSel cannot select a certifying block until the node
-- holds the certified EB's closure.
--
-- The other points are categorized into two tiers. The high-priority tier is the
-- points still worth voting on: those no older than @L = 3*L_hdr + L_vote +
-- L_diff@, in slots, as of the ledger at the current slot (ie whose slot is
-- @>= currentSlot - L@). It prioritizes /staler/ points. The low-priority tier
-- is the rest, and it prioritizes /fresher/ points.
--
-- When the node's ledger state is too old to know the current slot or @L@ there,
-- all uncertified points are categorized as the high-priority tier, and the
-- low-priority tier is empty. Certified points still precede them.
fetchPriorityTiers ::
  Maybe (SlotNo, Word64) -> [(LeiosPoint, ElectionFocus, v)] -> ([v], [v], [v])
fetchPriorityTiers mbHorizon offers =
  ( map payload $ sortOn slotOf certifiedOffers
  , map payload $ sortOn slotOf high
  , map payload $ sortOn (Down . slotOf) low
  )
 where
  (certifiedOffers, uncertifiedOffers) = partition certified offers
  (high, low) = partition (not . stale . slotOf) uncertifiedOffers

  certified (_, CertifiedFocus{}, _) = True
  certified _ = False
  slotOf (point, _, _) = pointSlotNo point
  payload (_, _, v) = v

  -- Test @a + l < s@ without overflowing near the end of the slot range.
  stale (SlotNo a) = case mbHorizon of
    Nothing -> False
    Just (SlotNo s, l) -> a < s && l < s - a

{-------------------------------------------------------------------------------
  Progressive assignment
-------------------------------------------------------------------------------}

-- | Index each half by point so the decision loop can skip points for
-- which nobody offers the missing half. An early body offer says nothing
-- about when the peer can serve its closure.
data PeerOffers = PeerOffers
  { bodyOffers :: !(Map LeiosPoint (BytesSize, StrictMaybe (LeiosEbByteSizes SizeLimit)))
  , closureOffers :: !(Map LeiosPoint Time)
  }
  deriving (Eq, Show)

emptyPeerOffers :: PeerOffers
emptyPeerOffers = PeerOffers Map.empty Map.empty

prunePeerOffers :: SlotNo -> PeerOffers -> PeerOffers
prunePeerOffers slot (PeerOffers bs cs) =
  PeerOffers (Map.dropWhileAntitone old bs) (Map.dropWhileAntitone old cs)
 where
  old = (< slot) . pointSlotNo

-- | Preserve the first closure offer time and any trusted ChainSync bounds.
-- A repeat with no new information need not wake the decision loop.
recordOfferAt :: Time -> LeiosPoint -> PeerOffer -> PeerOffers -> Maybe PeerOffers
recordOfferAt now point (MkPeerOffer bounds halves) (PeerOffers bs cs)
  | Nothing <- changedBody, not newClosure = Nothing
  | otherwise =
      Just $
        PeerOffers
          (maybe bs (\body -> Map.insert point body bs) changedBody)
          (if newClosure then Map.insert point now cs else cs)
 where
  newClosure = case halves of
    OfferedBody{} -> False
    _ -> Map.notMember point cs
  changedBody = case halves of
    OfferedBody size -> update size
    OfferedBodyAndClosure size -> update size
    OfferedClosure -> Nothing
  update size =
    let old = Map.lookup point bs
        trusted = case bounds of
          SNothing -> maybe SNothing snd old
          SJust{} -> bounds
        body = (size, trusted)
     in if old == Just body then Nothing else Just body

-- | Used at dispatch as well as when assessing a stalled request. A queued
-- request can have lost its focus or have been satisfied by another copy.
workStillNeeded :: L.Work LeiosPoint -> LeiosOutstanding peer -> Bool
workStillNeeded work out =
  isFocusedPoint point out && case (work, Map.lookup point (ebState out)) of
    (L.Body{}, Just (MkEbState _ NoBody)) -> True
    (L.Job _ jid, Just (MkEbState _ (BodyAcquired pool))) ->
      isJust (Jobs.lookupJob (Jobs.MkLeiosJobId jid) pool)
    _ -> False
 where
  point = L.workPoint work

-- | The bulk counterpart of 'pointFocus'. Both maps are ordered by slot.
-- Seek to the first candidate once, then walk them together. With several
-- elections in a slot, index just that slot so we avoid a quadratic scan
-- and a certificate wins even if another election only announced the EB.
focusedCandidates ::
  Map ElectionId ElectionFocus ->
  Map LeiosPoint EbState ->
  [(LeiosPoint, ElectionFocus, (LeiosPoint, EbFetchState))]
focusedCandidates focuses candidates = case Map.lookupMin candidates of
  Nothing -> []
  Just (first, _) ->
    let earlier e = electionSlot e < pointSlotNo first
     in match (Map.toAscList candidates) (Map.toAscList (Map.dropWhileAntitone earlier focuses))
 where
  match [] _ = []
  match _ [] = []
  match ps@((p, MkEbState _ progress) : points) fs@((e, f) : elections) =
    case compare (pointSlotNo p) slot of
      LT -> match points fs
      GT -> match ps elections
      EQ
        | (next, _) : _ <- elections
        , electionSlot next == slot ->
            let (same, more) = span ((== slot) . electionSlot . fst) fs
                (atSlot, rest) = span ((== slot) . pointSlotNo . fst) ps
                index = Map.fromListWith preferCertificate [(focusHash g, g) | (_, g) <- same]
             in [ (q, g, (q, st))
                | (q, MkEbState _ st) <- atSlot
                , Just g <- [Map.lookup (pointEbHash q) index]
                ]
                  ++ match rest more
        | otherwise ->
            let rest = match points fs
             in if pointEbHash p == focusHash f then (p, f, (p, progress)) : rest else rest
   where
    slot = electionSlot e
  focusHash (CertifiedFocus h) = h
  focusHash (AnnouncedFocus h) = h
  preferCertificate new@CertifiedFocus{} _ = new
  preferCertificate _ oldFocus = oldFocus

-- | The available sources shrink during one pass. A peer can run out of
-- credit for TXs and still fetch bodies, and vice versa. If the next job
-- would only fit after a refund, give it priority over smaller, later jobs.
data Sources m peer = Sources
  { bodies :: !(Map peer (R.Client m peer))
  , transactions :: !(Map peer (P.Score, R.Client m peer))
  , waiting :: !(Map peer (L.Work LeiosPoint))
  , admissions :: !(A.Batch peer)
  }

stopSource :: Ord peer => peer -> Sources m peer -> Sources m peer
stopSource peer sources =
  sources
    { bodies = Map.delete peer (bodies sources)
    , transactions = Map.delete peer (transactions sources)
    }

-- | Visit focused points in ledger priority order. Reserve each request in
-- STM against live client state. The caller holds the outstanding-state lock,
-- which serializes changes to the job pools with replies and peer removal.
assignRequests ::
  (IOLike m, Ord peer) =>
  R.Runtime m peer ->
  Time ->
  (SlotNo -> Either OutsideForecastRange (LeiosEbByteSizes SizeLimit)) ->
  Maybe (SlotNo, Word64) ->
  Map peer PeerOffers ->
  LeiosOutstanding peer ->
  m (LeiosOutstanding peer)
assignRequests rt now forecast horizon offers outstanding =
  fst <$> assignRequestsObserved rt now forecast horizon offers outstanding

-- | Publish the captured events after releasing the outstanding-state lock.
assignRequestsObserved ::
  (IOLike m, Ord peer) =>
  R.Runtime m peer ->
  Time ->
  (SlotNo -> Either OutsideForecastRange (LeiosEbByteSizes SizeLimit)) ->
  Maybe (SlotNo, Word64) ->
  Map peer PeerOffers ->
  LeiosOutstanding peer ->
  m (LeiosOutstanding peer, [A.Observation peer])
assignRequestsObserved rt now forecast horizon offers outstanding = do
  facts <- atomically $ readTVar (R.runtimeFacts rt)
  let responsive = Map.filter (not . R.blocked) (R.sessions facts)
      available = Map.intersection offers responsive
      (bodyPoints, bodyPeers) = offered available bodyOffers wantBodies
      (txPoints, txPeers) = offered available closureOffers wantTxs
      bodyClients = Map.mapWithKey (R.clientFor rt) (Map.intersection responsive bodyPeers)
      ranked =
        Map.mapWithKey
          (\peer session -> (P.effectiveScore now (R.closurePenalty session), R.clientFor rt peer session))
          (Map.intersection responsive txPeers)
      candidates = Map.union bodyPoints txPoints
      points = certified ++ recent ++ old
      (certified, recent, old) =
        fetchPriorityTiers horizon (focusedCandidates (elFocus outstanding) candidates)
      -- The loop alone marks peers blocked. A healthy source cannot become
      -- blocked during this pass. A blocked one can recover, so admission
      -- still checks the live owners before queuing a hedge.
      covered =
        Map.unionsWith NEIntSet.union $
          Map.elems $
            Map.intersection (requestedJobsPerPeer outstanding) responsive
  (out, sources) <-
    foldM (visit covered) (outstanding, Sources bodyClients ranked Map.empty A.emptyBatch) points
  reports <- A.collectAdmissions rt (admissions sources)
  -- A later source may have taken a job that stopped an earlier one.
  -- Give the earlier source a chance to use its remaining credit.
  unless (Map.null (waiting sources)) $ atomically $ do
    latest <- readTVar (R.runtimeFacts rt)
    when (any (\work -> not (R.workEligible work latest)) (waiting sources)) $
      W.notifyReadiness (R.runtimeReady rt)
  pure (out, reports)
 where
  -- Skip a peer for this whole pass if it offers only completed points
  -- or the wrong half. Once the last relevant peer runs out of credit
  -- we can skip ranking sources for all remaining points of that kind.
  offered available part requested = (points, relevant)
   where
    relevant = Map.filter (not . Map.disjoint requested . part) available
    -- Remove a point from the search as soon as any peer offers it.
    -- Ranking below still considers all its sources.
    points
      | Map.null relevant = Map.empty
      | otherwise =
          Map.difference requested $
            Map.foldl' (\missing book -> Map.difference missing (part book)) requested relevant
  (wantBodies, wantTxs) = Map.partition isBody (Map.filter unfinished (ebState outstanding))
  isBody (MkEbState _ NoBody) = True
  isBody _ = False
  unfinished (MkEbState _ (BodyAcquired pool)) = not (Jobs.nullJobPool pool)
  unfinished _ = True

  visit _ state@(_, sources) (point, NoBody) =
    offerBody point state (Map.toAscList (bodies sources))
  visit covered state@(_, sources) (point, BodyAcquired pool)
    | Map.null (transactions sources) = pure state
    | otherwise =
        assignJobs point pool state held (orderedClosureSources point (transactions sources) offers)
   where
    held = maybe IntSet.empty NEIntSet.toSet (Map.lookup point covered)

  offerBody _ state [] = pure state
  offerBody point state@(out, previous) ((peer, client) : rest) =
    case Map.lookup peer offers >>= Map.lookup point . bodyOffers of
      Just (size, supplied)
        | Just limits <- bounds point supplied -> do
            let req = LeiosBlockRequest (MkLeiosBlockRequest point size limits)
            (result, batch) <- A.admit client now SNothing req (admissions previous)
            let sources = previous{admissions = batch}
            case result of
              Right _ -> pure (out, sources)
              Left R.WorkIneligible -> pure (out, sources)
              Left (R.ReservationRejected L.BodyCountLimit) ->
                offerBody point (out, sources{bodies = Map.delete peer (bodies sources)}) rest
              Left (R.ReservationRejected L.SamePeerCopy) -> offerBody point (out, sources) rest
              Left _ -> offerBody point (out, stopSource peer sources) rest
      _ -> offerBody point state rest
  bounds point supplied = case supplied of
    SJust trusted -> Just trusted
    SNothing -> either (const Nothing) Just (forecast (pointSlotNo point))

  -- Job membership is fixed during a pass. As soon as all jobs have
  -- responsive sources we can skip the rest, even the initial ranking.
  assignJobs _ original state held _
    | Jobs.allJobsCovered held original = pure state
  assignJobs _ _ state _ [] = pure state
  assignJobs point original state@(out, sources) held (client : rest) = do
    (out', sources') <- case Map.lookup point (ebState out) of
      Just (MkEbState onset (BodyAcquired pool)) -> go onset held pool out (admissions sources)
      _ -> pure state
    -- Exclude successful picks for the rest of the sources, even if
    -- this peer deferred a larger job or could never afford it.
    let held' = case Map.lookup peer (requestedJobsPerPeer out') >>= Map.lookup point of
          Nothing -> held
          Just picks -> IntSet.union held (NEIntSet.toSet picks)
    assignJobs point original (out', sources') held' rest
   where
    peer = R.clientPeer client
    selection = case Map.lookup peer (transactions sources) of
      Just (score, _) ->
        let offeredAt = Map.lookup peer offers >>= Map.lookup point . closureOffers
         in SJust (FetchSelection now score (maybe SNothing SJust offeredAt))
      Nothing -> SNothing
    go onset tried pool acc batch =
      case Jobs.pickLeastRequestedJobExcept (leiosFetchPrng acc) tried pool of
        Nothing -> pure (acc, sources{admissions = batch})
        Just (jid@(Jobs.MkLeiosJobId i), job, nextPool, nextPrng) -> do
          let req = LeiosBlockTxsRequest (MkLeiosBlockTxsRequest point jid job)
              next = acc{leiosFetchPrng = nextPrng}
          (result, batch') <- A.admit client now selection req batch
          let more jobs out' = go onset (IntSet.insert i tried) jobs out' batch'
              updated = sources{admissions = batch'}
          case result of
            Right _ ->
              more
                nextPool
                next
                  { ebState = Map.insert point (MkEbState onset (BodyAcquired nextPool)) (ebState acc)
                  , requestedJobsPerPeer =
                      Map.insertWith
                        (Map.unionWith NEIntSet.union)
                        peer
                        (Map.singleton point (NEIntSet.singleton i))
                        (requestedJobsPerPeer acc)
                  }
            Left (R.ReservationRejected L.TransactionCreditLimit) ->
              pure
                ( next
                , updated
                    { transactions = Map.delete peer (transactions sources)
                    , waiting = Map.insert peer (L.Job point i) (waiting sources)
                    }
                )
            Left R.SourceClosed -> pure (next, stopSource peer updated)
            Left R.SourceBlocked -> pure (next, stopSource peer updated)
            Left (R.ReservationRejected L.RequestCountLimit) -> pure (next, stopSource peer updated)
            -- Already owned, being written, or too large even for this
            -- peer's entire credit. A different job might be serviceable.
            Left _ -> more pool next

-- | Rank closure sources by fewer recent stalls, earlier closure offer,
-- then peer order. A poor rank never disqualifies a source.
orderedClosureSources ::
  Ord peer =>
  LeiosPoint ->
  Map peer (P.Score, R.Client m peer) ->
  Map peer PeerOffers ->
  [R.Client m peer]
orderedClosureSources point clients offers =
  map snd $
    sortOn
      fst
      [ ((score, at, peer), client)
      | (peer, (score, client)) <- Map.toAscList clients
      , Just at <- [Map.lookup peer offers >>= Map.lookup point . closureOffers]
      ]
