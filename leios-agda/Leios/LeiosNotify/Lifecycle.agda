-- A refinement of the LeiosNotify state machine: the protocol framing states
-- are paired with a semantic environment, so that a server-side trace can
-- only ever
--
--   * announce with each (issuer, election slot) at most once — announcing
--     two EBs from one election is equivocation and not expressible;
--   * offer a block only for a point some announcement named, at most once;
--   * offer a block's txs only after offering its block, at most once;
--
-- all enforced by TYPING: each message constructor demands evidence about the
-- environment and its target state records the move, so ill-ordered traces
-- are not expressible.
--
-- An announcement names exactly ONE point, but one point may be named by MANY
-- announcements (its identity is the announcing RB's hash; re-announcements
-- across elections are legal). The offer lifecycle is per POINT: the point
-- enters phase 'announced' at its first announcement, and later announcements
-- of the same point leave its phase alone.
--
-- Fidelity notes w.r.t. the implementation (commit 02c70c5904):
--   * announcement-before-offer is intended there too (LeiosNotify.Type's
--     MsgLeiosBlockOffer comment: an upstream may offer an EB once it has
--     sent an announcement of this hash);
--   * a double offer of one point is a protocol violation ("Offering one
--     point twice costs the peer its connection") — here impossible, since
--     each offer consumes its phase;
--   * BUT the implementation tolerates the two offers in EITHER order
--     (LeiosFetch.Decision's OfferedHalves: "The two LeiosNotify offers are
--     independent messages"; OfferedClosure without a body offer is a
--     representable state). This module specifies the STRICT order; the
--     implementation-faithful variant would split 'Phase' into independent
--     body/closure flags gated only on 'announced'.
module Leios.LeiosNotify.Lifecycle where

open import Data.List.Base using (List; []; _∷_; map)
open import Data.List.Membership.Propositional using (_∈_; _∉_)
open import Data.List.Relation.Unary.All using (All; []; _∷_)
import Data.List.Relation.Unary.All as All
open import Data.List.Relation.Unary.All.Properties using (¬Any⇒All¬)
open import Data.List.Relation.Unary.AllPairs using ([]; _∷_)
open import Data.List.Relation.Unary.Any using (here; there)
open import Data.List.Relation.Unary.Unique.Propositional using (Unique)
open import Data.Nat.Base using (ℕ; suc; _≤_)
open import Data.Product using (_×_; _,_; proj₁)
open import Data.Vec.Base using (Vec)

open import Leios.Constants using (leiosNotifyMaxVotesPerMessage)
open import Leios.Messages using (Point; ByteSize; Slot)
open import Leios.Protocol using (Trace; done; _⨾_)
import Leios.LeiosNotify as Plain
open Plain using (Announcement; Vote; State; StIdle; StBusy; StQuit; StDone)

-- What the machine reads off an announcing RB header (abstract here): who
-- issued it, which election slot it spends, and the ONE point it announces.
-- The announcement itself is identified by the RB hash; the machine only
-- needs these projections.
postulate
  Issuer : Set
  issuer : Announcement → Issuer
  electionSlot : Announcement → Slot
  announcedPoint : Announcement → Point

------------------------------------------------------------------------
-- The semantic environment: spent elections, and per-point phases

-- An election a server has announced with already.
Election : Set
Election = Issuer × Slot

-- Per-point offer lifecycle.
data Phase : Set where
  announced : Phase -- some announcement named it, no offers yet
  bodyOffered : Phase -- MsgLeiosBlockOffer sent
  closureOffered : Phase -- MsgLeiosBlockTxsOffer sent; terminal

Env : Set
Env = List (Point × Phase)

-- Membership is stdlib's propositional _∈_ (Any (x ≡_)). What stdlib lacks
-- is the in-place list update at a membership position (its updateAt wants a
-- Fin index); defining it structurally over the proof keeps the All lemmas
-- two-liners.
update : {A : Set} {x : A} {xs : List A} → x ∈ xs → A → List A
update {xs = _ ∷ rest} (here _) y = y ∷ rest
update {xs = z ∷ _} (there m) y = z ∷ update m y

-- A point not yet in the environment, in any phase.
Fresh : Point → Env → Set
Fresh p env = p ∉ map proj₁ env

-- What announcing point p does to the phase map: the first announcement of p
-- enters it at 'announced'; an announcement of an already-tracked point (in
-- whatever phase) leaves the map alone.
data AnnPoint (p : Point) : Env → Env → Set where
  first : ∀ {env} → Fresh p env → AnnPoint p env ((p , announced) ∷ env)
  again : ∀ {env ph} → (p , ph) ∈ env → AnnPoint p env env

------------------------------------------------------------------------
-- The refined state machine

RState : Set
RState = State × List Election × Env

data Msg : RState → RState → Set where
  MsgDone : ∀ {els env} → Msg (StQuit , els , env) (StDone , els , env)
  MsgQuit : ∀ {els env} → Msg (StIdle , els , env) (StQuit , els , env)
  MsgCanceled : ∀ {els env} → Msg (StBusy , els , env) (StIdle , els , env)
  MsgLeiosNotificationRequestNext :
    ∀ {els env} → Msg (StIdle , els , env) (StBusy , els , env)
  MsgLeiosBlockAnnouncement :
    ∀ {els env env'} (a : Announcement) →
    (issuer a , electionSlot a) ∉ els →
    AnnPoint (announcedPoint a) env env' →
    Msg (StBusy , els , env) (StIdle , ((issuer a , electionSlot a) ∷ els) , env')
  MsgLeiosBlockOffer :
    ∀ {els env} (p : Point) (size : ByteSize) →
    (m : (p , announced) ∈ env) →
    Msg (StBusy , els , env) (StIdle , els , update m (p , bodyOffered))
  MsgLeiosBlockTxsOffer :
    ∀ {els env} (p : Point) →
    (m : (p , bodyOffered) ∈ env) →
    Msg (StBusy , els , env) (StIdle , els , update m (p , closureOffered))
  MsgLeiosVotes :
    ∀ {els env n} →
    suc n ≤ leiosNotifyMaxVotesPerMessage →
    Vec Vote (suc n) →
    Msg (StBusy , els , env) (StIdle , els , env)

LifecycleTrace : RState → RState → Set
LifecycleTrace = Trace Msg

------------------------------------------------------------------------
-- Every refined trace is a plain LeiosNotify trace: the refinement only
-- removes runs, it does not invent new protocol behaviour.

eraseMsg : ∀ {rs rs' : RState} → Msg rs rs' → Plain.Msg (proj₁ rs) (proj₁ rs')
eraseMsg MsgDone = Plain.MsgDone
eraseMsg MsgQuit = Plain.MsgQuit
eraseMsg MsgCanceled = Plain.MsgCanceled
eraseMsg MsgLeiosNotificationRequestNext = Plain.MsgLeiosNotificationRequestNext
eraseMsg (MsgLeiosBlockAnnouncement a _ _) = Plain.MsgLeiosBlockAnnouncement a
eraseMsg (MsgLeiosBlockOffer p size _) = Plain.MsgLeiosBlockOffer p size
eraseMsg (MsgLeiosBlockTxsOffer p _) = Plain.MsgLeiosBlockTxsOffer p
eraseMsg (MsgLeiosVotes le vs) = Plain.MsgLeiosVotes le vs

erase :
  ∀ {rs rs' : RState} →
  LifecycleTrace rs rs' →
  Plain.NotifyTrace (proj₁ rs) (proj₁ rs')
erase done = done
erase (m ⨾ t) = eraseMsg m ⨾ erase t

------------------------------------------------------------------------
-- No equivocation: a trace from no spent elections never announces with one
-- (issuer, election slot) twice.

unique-elections :
  ∀ {q els env q' els' env'} →
  LifecycleTrace ((q , els , env)) ((q' , els' , env')) →
  Unique els → Unique els'
unique-elections done u = u
unique-elections (MsgDone ⨾ t) u = unique-elections t u
unique-elections (MsgQuit ⨾ t) u = unique-elections t u
unique-elections (MsgCanceled ⨾ t) u = unique-elections t u
unique-elections (MsgLeiosNotificationRequestNext ⨾ t) u = unique-elections t u
unique-elections (MsgLeiosVotes _ _ ⨾ t) u = unique-elections t u
unique-elections (MsgLeiosBlockAnnouncement a notSpent _ ⨾ t) u =
  unique-elections t (¬Any⇒All¬ _ notSpent ∷ u)
unique-elections (MsgLeiosBlockOffer _ _ _ ⨾ t) u = unique-elections t u
unique-elections (MsgLeiosBlockTxsOffer _ _ ⨾ t) u = unique-elections t u

no-equivocation :
  ∀ {q els env} →
  LifecycleTrace ((StIdle , [] , [])) ((q , els , env)) →
  Unique els
no-equivocation t = unique-elections t []

------------------------------------------------------------------------
-- The lifecycle theorem: in any refined trace from an empty environment,
-- a point that reached 'closureOffered' had an announcement, then a block
-- offer, then a txs offer, in that chronological order.

data Event : Set where
  evAnnounce evBlockOffer evTxsOffer : Point → Event

-- Prepend a message's events onto a NEWEST-FIRST log.
eventsOf : ∀ {rs rs' : RState} → Msg rs rs' → List Event → List Event
eventsOf (MsgLeiosBlockAnnouncement a _ _) h = evAnnounce (announcedPoint a) ∷ h
eventsOf (MsgLeiosBlockOffer p _ _) h = evBlockOffer p ∷ h
eventsOf (MsgLeiosBlockTxsOffer p _) h = evTxsOffer p ∷ h
eventsOf _ h = h

-- The NEWEST-FIRST event log of a trace, prepended onto an older log.
collect : ∀ {rs rs' : RState} → LifecycleTrace rs rs' → List Event → List Event
collect done h = h
collect (m ⨾ t) h = collect t (eventsOf m h)

-- Order-preserving containment.
data _⊑_ {A : Set} : List A → List A → Set where
  stop : ∀ {ys} → [] ⊑ ys
  skip : ∀ {xs y ys} → xs ⊑ ys → xs ⊑ (y ∷ ys)
  take : ∀ {x xs ys} → xs ⊑ ys → (x ∷ xs) ⊑ (x ∷ ys)

-- What a phase promises about the (newest-first) log.
trail : Point → Phase → List Event
trail p announced = evAnnounce p ∷ []
trail p bodyOffered = evBlockOffer p ∷ evAnnounce p ∷ []
trail p closureOffered = evTxsOffer p ∷ evBlockOffer p ∷ evAnnounce p ∷ []

EntryOK : List Event → Point × Phase → Set
EntryOK h (p , ph) = trail p ph ⊑ h

Inv : Env → List Event → Set
Inv env h = All (EntryOK h) env

all-update :
  {A : Set} {P : A → Set} {x y : A} {xs : List A} →
  (m : x ∈ xs) → All P xs → P y → All P (update m y)
all-update (here _) (_ ∷ pxs) py = py ∷ pxs
all-update (there m) (px ∷ pxs) py = px ∷ all-update m pxs py

inv-ext : ∀ {env h e} → Inv env h → Inv env (e ∷ h)
inv-ext = All.map skip

sound :
  ∀ {q els env q' els' env'} →
  (t : LifecycleTrace ((q , els , env)) ((q' , els' , env'))) →
  ∀ {h} → Inv env h → Inv env' (collect t h)
sound done inv = inv
sound (MsgDone ⨾ t) inv = sound t inv
sound (MsgQuit ⨾ t) inv = sound t inv
sound (MsgCanceled ⨾ t) inv = sound t inv
sound (MsgLeiosNotificationRequestNext ⨾ t) inv = sound t inv
sound (MsgLeiosVotes _ _ ⨾ t) inv = sound t inv
sound (MsgLeiosBlockAnnouncement a _ (first _) ⨾ t) inv =
  sound t (take stop ∷ inv-ext inv)
sound (MsgLeiosBlockAnnouncement a _ (again _) ⨾ t) inv =
  sound t (inv-ext inv)
sound (MsgLeiosBlockOffer p _ m ⨾ t) inv =
  sound t (all-update m (inv-ext inv) (take (All.lookup inv m)))
sound (MsgLeiosBlockTxsOffer p m ⨾ t) inv =
  sound t (all-update m (inv-ext inv) (take (All.lookup inv m)))

-- THE LIFECYCLE PROPERTY. Reading the newest-first log right to left: an
-- announcement of the point came first, then the block offer, then the txs
-- offer. (The announcement event the trail points at is the point's FIRST;
-- further announcements of it may appear anywhere in the log.)
closure-lifecycle :
  ∀ {q els env} →
  (t : LifecycleTrace ((StIdle , [] , [])) ((q , els , env))) →
  ∀ {p} →
  (p , closureOffered) ∈ env →
  (evTxsOffer p ∷ evBlockOffer p ∷ evAnnounce p ∷ []) ⊑ collect t []
closure-lifecycle t m = All.lookup (sound t []) m
