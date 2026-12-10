-- A refinement of the LeiosNotify state machine: the protocol framing states
-- are paired with a semantic environment, so that a server-side trace can
-- only ever
--
--   * announce with each (issuer, election slot) at most TWICE, and the
--     second only if it differs from the first — equivocation evidence is
--     representable, but a repeat or a third is not;
--   * offer a block only for a point some announcement named, at most once;
--   * offer a block's txs only after offering its block, at most once;
--
-- all enforced by TYPING: each message constructor demands evidence about the
-- environment and its target state records the move, so ill-ordered traces
-- are not expressible. "Honest" names the DISTINCTION from TypedProtocol,
-- not a claim about the announcing party: a peer following this state
-- machine correctly tracks and rejects what the typed protocol alone can't
-- -- including correctly recording EVIDENCE of another party's dishonesty
-- (equivocation) rather than merely being unable to express it.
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
module Leios.LeiosNotify.HonestProtocol where

open import Data.List.Base using (List; []; _∷_; map)
open import Data.List.Membership.Propositional using (_∈_; _∉_)
open import Data.List.Relation.Unary.All using (All; []; _∷_)
import Data.List.Relation.Unary.All as All
open import Data.List.Relation.Unary.All.Properties using (¬Any⇒All¬)
open import Data.List.Relation.Unary.AllPairs using ([]; _∷_)
open import Data.List.Relation.Unary.Any using (here; there)
open import Data.List.Relation.Unary.Unique.Propositional using (Unique)
open import Data.Maybe.Base using (Maybe; just; nothing)
import Data.Maybe.Base as Maybe
open import Data.Nat.Base using (ℕ; suc; _≤_)
open import Data.Nat.Properties using (_≟_)
open import Data.Product using (Σ; _×_; _,_; proj₁)
open import Data.Product.Properties using (≡-dec)
open import Data.Vec.Base using (Vec)
open import Relation.Nullary using (Dec; yes; no)
open import Relation.Binary.PropositionalEquality using (_≡_; _≢_; refl)

open import Leios.Constants using (leiosNotifyMaxVotesPerMessage)
open import Leios.Messages using (Point; mkPoint; ByteSize; Slot; Hash)
import Leios.Protocol as Protocol
open Protocol using (done; _⨾_)
import Leios.LeiosNotify.TypedProtocol
open Leios.LeiosNotify.TypedProtocol using (Announcement; Vote)

------------------------------------------------------------------------
-- The semantic environment: spent elections, and per-point phases

-- Membership is stdlib's propositional _∈_ (Any (x ≡_)). What stdlib lacks
-- is the in-place list update at a membership position (its updateAt wants a
-- Fin index); defining it structurally over the proof keeps the All lemmas
-- two-liners.
update : {A : Set} {x : A} {xs : List A} → x ∈ xs → A → List A
update {xs = _ ∷ rest} (here _) y = y ∷ rest
update {xs = z ∷ _} (there m) y = z ∷ update m y

-- Everything below is parameterized over the announcement/election/point/
-- vote types PLUS decidable equality on each (except Vote, needed only to
-- instantiate the matching TypedProtocol instantiation for 'lift' below) --
-- mirroring 'Eq anc' on Announcements.hs's 'insert', 'Ord ElectionId' on its
-- 'Strict.Map' key, and 'Eq Point'/'Ord Point' wherever the real
-- implementation keys a Map/Set by Point (e.g. LeiosFetch.Decision's offer
-- tracking). A theorem proved here holds for ANY such instantiation; the
-- 'Spec' instantiation below plugs in the actual (abstract)
-- Announcement/ElectionId/Point/Vote used by the rest of this file, while a
-- fully concrete instantiation (see HonestProtocol/Example.agda) lets a
-- trace be written down directly and checked by 'refl', since there EVERY
-- decidable-equality parameter actually computes instead of being an opaque
-- postulate -- including Point's, which is why Point is a parameter here
-- rather than fixed to the real 'Leios.Messages.Point': fixing it would
-- leave a concrete instantiation stuck on '_≟-Point_' the moment 'ebState'
-- is touched, exactly as abstract a postulate as Announcement/ElectionId
-- would be without this genericity.
module WithAnnouncements
  (Announcement : Set)
  (ElectionId : Set)
  (Point : Set)
  (Vote : Set)
  (announcementElectionId : Announcement → ElectionId)
  (announcementPoint : Announcement → Point)
  (_≟-Announcement_ : (a b : Announcement) → Dec (a ≡ b))
  (_≟-ElectionId_ : (a b : ElectionId) → Dec (a ≡ b))
  (_≟-Point_ : (p q : Point) → Dec (p ≡ q))
  where

  -- The matching TypedProtocol instantiation for THIS (Announcement, Vote,
  -- Point) triple -- both 'Msg's own type (paired with 'Typed.State') and
  -- 'lift'/'liftMsg' (bridging from 'Typed.Msg'/'Typed.Trace') need it.
  module Typed = Leios.LeiosNotify.TypedProtocol.WithAnnouncement Announcement Vote Point

  -- Per-point offer lifecycle.
  data Phase : Set where
    announced : Phase -- some announcement named it, no offers yet
    bodyOffered : Phase -- MsgLeiosBlockOffer sent
    closureOffered : Phase -- MsgLeiosBlockTxsOffer sent; terminal

  EbOfferState : Set
  EbOfferState = List (Point × Phase)

  -- What a peer has announced for one election so far (Announcements.hs's
  -- 'SeenAnnouncements'): at most two, the second only if it differs from
  -- the first.
  data SeenAnnouncements : Set where
    oneAnnouncement : Announcement → SeenAnnouncements
    twoAnnouncements : Announcement → Announcement → SeenAnnouncements

  -- Every election this peer has announced with, and what was seen for each.
  AnnouncementState : Set
  AnnouncementState = List (ElectionId × SeenAnnouncements)

  record State : Set where
    constructor mkState
    field
      ebState : EbOfferState
      announceState : AnnouncementState

  -- A fresh point enters 'ebState' at 'announced'; an already-tracked point
  -- (in ANY phase) is left alone -- an announcement only matters for the
  -- offer lifecycle the FIRST time it names a point (re-announcements, and
  -- announcements of an already-offered point, leave 'ebState' untouched).
  -- Always succeeds: announcing can never be rejected on the 'ebState' side.
  insertAnnouncedPoint : Point → EbOfferState → EbOfferState
  insertAnnouncedPoint p [] = (p , announced) ∷ []
  insertAnnouncedPoint p ((q , ph) ∷ rest) with p ≟-Point q
  ... | yes _ = (q , ph) ∷ rest
  ... | no _ = (q , ph) ∷ insertAnnouncedPoint p rest

  -- 'Announcements.hs's 'insert'. 'upd' (mirroring its own 'where'-local
  -- helper of the same name) accepts one announcement into one election's
  -- bucket as an actual, reducible function rather than a hand-proved
  -- relation: 'nothing' is a repeat (ErrRepeat) or a third (ErrThird), both
  -- rejections with nowhere further to record either. 'go' walks the
  -- assoc-list to find (or not find) this announcement's election bucket,
  -- and also advances 'ebState' via 'insertAnnouncedPoint'.
  insertAnnouncement : Announcement → State → Maybe State
  insertAnnouncement ann st =
    Maybe.map
      (λ ast → record st
        { announceState = ast
        ; ebState = insertAnnouncedPoint (announcementPoint ann) (State.ebState st)
        })
      (go (State.announceState st))
   where
    upd : SeenAnnouncements → Maybe SeenAnnouncements
    upd (oneAnnouncement x) with ann ≟-Announcement x
    ... | yes _ = nothing                         -- ErrRepeat
    ... | no _ = just (twoAnnouncements x ann)     -- equivocation evidence
    upd (twoAnnouncements _ _) = nothing            -- ErrThird

    go : AnnouncementState → Maybe AnnouncementState
    go [] = just ((announcementElectionId ann , oneAnnouncement ann) ∷ [])
    go ((eid , seen) ∷ rest) with announcementElectionId ann ≟-ElectionId eid
    ... | no _ = Maybe.map ((eid , seen) ∷_) (go rest)
    ... | yes _ = Maybe.map (λ seen' → (eid , seen') ∷ rest) (upd seen)

  -- 'MsgLeiosBlockOffer' ("an upstream may offer an EB once it has sent an
  -- announcement of this hash"): the point must already be 'announced'.
  -- Advances it to 'bodyOffered'; a double offer ('bodyOffered'/
  -- 'closureOffered' already) is rejected, matching "offering one point
  -- twice costs the peer its connection". A point never announced at all
  -- is rejected the same way 'insertAnnouncement' rejects a stale election.
  insertOffer : Point → State → Maybe State
  insertOffer p st = Maybe.map (λ ebs → record st { ebState = ebs }) (go (State.ebState st))
   where
    go : EbOfferState → Maybe EbOfferState
    go [] = nothing
    go ((q , ph) ∷ rest) with p ≟-Point q
    ... | no _ = Maybe.map ((q , ph) ∷_) (go rest)
    ... | yes _ with ph
    ...   | announced = just ((q , bodyOffered) ∷ rest)
    ...   | bodyOffered = nothing
    ...   | closureOffered = nothing

  -- 'MsgLeiosBlockTxsOffer': the point's body must ALREADY be offered. This
  -- module specifies this STRICT order; see the header comment on the
  -- implementation's looser tolerance (the two offers there are
  -- independent). Advances to 'closureOffered', terminal.
  insertTxsOffer : Point → State → Maybe State
  insertTxsOffer p st = Maybe.map (λ ebs → record st { ebState = ebs }) (go (State.ebState st))
   where
    go : EbOfferState → Maybe EbOfferState
    go [] = nothing
    go ((q , ph) ∷ rest) with p ≟-Point q
    ... | no _ = Maybe.map ((q , ph) ∷_) (go rest)
    ... | yes _ with ph
    ...   | announced = nothing
    ...   | bodyOffered = just ((q , closureOffered) ∷ rest)
    ...   | closureOffered = nothing

  -- ----------------------------------------------------------------------
  -- -- The refined state machine

  data Msg : (Typed.State × State) → (Typed.State × State) → Set where
    MsgDone : ∀ {st} → Msg (Typed.StQuit , st) (Typed.StDone , st)
    MsgQuit : ∀ {st} → Msg (Typed.StIdle , st) (Typed.StQuit , st)
    MsgCanceled : ∀ {st} → Msg (Typed.StBusy , st) (Typed.StIdle , st)
    MsgLeiosNotificationRequestNext : ∀ {st} → Msg (Typed.StIdle , st) (Typed.StBusy , st)
    -- Each condition is just an EQUATION about what a computable function
    -- returns: no bespoke constructors, no hand-built membership/inequality
    -- proofs where the decidable-equality parameters actually reduce.
    MsgLeiosBlockAnnouncement :
      ∀ {st st' : State} (ann : Announcement) →
      insertAnnouncement ann st ≡ just st' →
      Msg (Typed.StBusy , st) (Typed.StIdle , st')
    MsgLeiosBlockOffer :
      ∀ {st st' : State} (p : Point) (size : ByteSize) →
      insertOffer p st ≡ just st' →
      Msg (Typed.StBusy , st) (Typed.StIdle , st')
    MsgLeiosBlockTxsOffer :
      ∀ {st st' : State} (p : Point) →
      insertTxsOffer p st ≡ just st' →
      Msg (Typed.StBusy , st) (Typed.StIdle , st')

  Trace : (Typed.State × State) → (Typed.State × State) → Set
  Trace = Protocol.Trace Msg

  -- ----------------------------------------------------------------------
  -- -- Lifting an UNREFINED plain trace (what a wire log actually looks
  -- -- like: messages with no side-conditions attached) into a refined one,
  -- -- by replaying it through the semantic state machine. 'nothing' means
  -- -- this message stream is not a valid run -- a genuine protocol
  -- -- violation (ErrRepeat/ErrThird) at the first message where it fails,
  -- -- not merely "not yet modeled". This is the computational counterpart
  -- -- to 'erase' (commented out below): 'erase' forgets a refined trace
  -- -- back down to a plain one (always succeeds, total); 'lift' tries to
  -- -- recover the semantic annotations a plain trace implies (may fail,
  -- -- partial). Only possible because 'insertAnnouncement'/'insertOffer'/
  -- -- 'insertTxsOffer' are actual functions here, not hand-proved relations.
  liftMsg :
    ∀ {q q' : Typed.State} →
    Typed.Msg q q' → (st : State) → Maybe (Σ State (λ st' → Msg (q , st) (q' , st')))
  liftMsg Typed.MsgDone st = just (st , MsgDone)
  liftMsg Typed.MsgQuit st = just (st , MsgQuit)
  liftMsg Typed.MsgCanceled st = just (st , MsgCanceled)
  liftMsg Typed.MsgLeiosNotificationRequestNext st =
    just (st , MsgLeiosNotificationRequestNext)
  liftMsg (Typed.MsgLeiosBlockAnnouncement a) st with insertAnnouncement a st in eq
  ... | nothing = nothing
  ... | just st' = just (st' , MsgLeiosBlockAnnouncement a eq)
  liftMsg (Typed.MsgLeiosBlockOffer p size) st with insertOffer p st in eq
  ... | nothing = nothing
  ... | just st' = just (st' , MsgLeiosBlockOffer p size eq)
  liftMsg (Typed.MsgLeiosBlockTxsOffer p) st with insertTxsOffer p st in eq
  ... | nothing = nothing
  ... | just st' = just (st' , MsgLeiosBlockTxsOffer p eq)
  -- MsgLeiosVotes: 'Msg' has no refined constructor for it yet (see the
  -- commented-out block below), so there is nothing to lift it TO -- not a
  -- judgment that Votes messages are themselves invalid. Revisit once that
  -- constructor returns.
  liftMsg (Typed.MsgLeiosVotes _ _) _ = nothing

  lift :
    ∀ {q q' : Typed.State} →
    Typed.Trace q q' → (st : State) →
    Maybe (Σ State (λ st' → Trace (q , st) (q' , st')))
  lift done st = just (st , done)
  lift (m ⨾ t) st with liftMsg m st
  ... | nothing = nothing
  ... | just (st1 , m') with lift t st1
  ...   | nothing = nothing
  ...   | just (st' , t') = just (st' , m' ⨾ t')

------------------------------------------------------------------------
-- The instantiation used by the rest of this file: Announcement is
-- Leios.LeiosNotify.TypedProtocol.Announcement (abstract). Only genuinely
-- INDEPENDENT facts about an
-- announcement are postulated -- who issued it, which slot its election
-- proof spends, the endorser block it names, and its own identity (the RB
-- hash, e.g. what Votes' "announcing_rb_hash" refers to). 'ElectionId' and
-- 'Point' are DERIVED from these as plain functions/type aliases below, not
-- independently postulated, so they cannot drift out of sync with what an
-- announcement actually carries (previously 'ElectionId'/'announcementPoint'
-- were their own postulates, which could in principle have disagreed with
-- announcementSlot/announcementIssuer/announcementEndorserBlock).
postulate
  Issuer : Set
  announcementSlot : Announcement → Slot
  announcementIssuer : Announcement → Issuer
  announcementEndorserBlock : Announcement → Hash
  announcementRankingBlock : Announcement → Hash
  _≟-Announcement_ : (a b : Announcement) → Dec (a ≡ b)
  _≟-Issuer_ : (a b : Issuer) → Dec (a ≡ b)
  _≟-Point_ : (p q : Point) → Dec (p ≡ q)

-- ElectionId = (slot, electee): Announcements.hs's 'inSlot' ("'ElectionId'
-- orders slot-first, so those elections are a contiguous range").
ElectionId : Set
ElectionId = Slot × Issuer

announcementElectionId : Announcement → ElectionId
announcementElectionId ann = announcementSlot ann , announcementIssuer ann

-- Mirrors 'Ord ElectionId' on Announcements.hs's 'Strict.Map' key
-- (decidable equality is all the ordering this module needs); the slot's
-- piece is free since Slot = ℕ, so only Issuer's needs its own postulate.
_≟-ElectionId_ : (a b : ElectionId) → Dec (a ≡ b)
_≟-ElectionId_ = ≡-dec _≟_ _≟-Issuer_

-- Point = [slotno, eb_hash] (Leios.Messages's CDDL comment): the point an
-- announcement names is its election's slot together with the EB hash it
-- carries.
announcementPoint : Announcement → Point
announcementPoint ann = mkPoint (announcementSlot ann) (announcementEndorserBlock ann)

open WithAnnouncements
  Announcement ElectionId Point Vote announcementElectionId announcementPoint
  _≟-Announcement_ _≟-ElectionId_ _≟-Point_
  public

--   MsgLeiosVotes :
--     ∀ {els env n} →
--     suc n ≤ leiosNotifyMaxVotesPerMessage →
--     Vec Vote (suc n) →
--     Msg (StBusy , els , env) (StIdle , els , env)

-- ------------------------------------------------------------------------
-- -- Every refined trace is a plain LeiosNotify trace: the refinement only
-- -- removes runs, it does not invent new protocol behaviour.

-- eraseMsg : ∀ {rs rs' : RState} → Msg rs rs' → Typed.Msg (proj₁ rs) (proj₁ rs')
-- eraseMsg MsgDone = Typed.MsgDone
-- eraseMsg MsgQuit = Typed.MsgQuit
-- eraseMsg MsgCanceled = Typed.MsgCanceled
-- eraseMsg MsgLeiosNotificationRequestNext = Typed.MsgLeiosNotificationRequestNext
-- eraseMsg (MsgLeiosBlockAnnouncement a _ _) = Typed.MsgLeiosBlockAnnouncement a
-- eraseMsg (MsgLeiosBlockOffer p size _) = Typed.MsgLeiosBlockOffer p size
-- eraseMsg (MsgLeiosBlockTxsOffer p _) = Typed.MsgLeiosBlockTxsOffer p
-- eraseMsg (MsgLeiosVotes le vs) = Typed.MsgLeiosVotes le vs

-- erase :
--   ∀ {rs rs' : RState} →
--   Trace rs rs' →
--   Typed.Trace (proj₁ rs) (proj₁ rs')
-- erase done = done
-- erase (m ⨾ t) = eraseMsg m ⨾ erase t

-- ------------------------------------------------------------------------
-- -- No equivocation: a trace from no spent elections never announces with one
-- -- (issuer, election slot) twice.

-- unique-elections :
--   ∀ {q els env q' els' env'} →
--   Trace ((q , els , env)) ((q' , els' , env')) →
--   Unique els → Unique els'
-- unique-elections done u = u
-- unique-elections (MsgDone ⨾ t) u = unique-elections t u
-- unique-elections (MsgQuit ⨾ t) u = unique-elections t u
-- unique-elections (MsgCanceled ⨾ t) u = unique-elections t u
-- unique-elections (MsgLeiosNotificationRequestNext ⨾ t) u = unique-elections t u
-- unique-elections (MsgLeiosVotes _ _ ⨾ t) u = unique-elections t u
-- unique-elections (MsgLeiosBlockAnnouncement a notSpent _ ⨾ t) u =
--   unique-elections t (¬Any⇒All¬ _ notSpent ∷ u)
-- unique-elections (MsgLeiosBlockOffer _ _ _ ⨾ t) u = unique-elections t u
-- unique-elections (MsgLeiosBlockTxsOffer _ _ ⨾ t) u = unique-elections t u

-- no-equivocation :
--   ∀ {q els env} →
--   Trace ((StIdle , [] , [])) ((q , els , env)) →
--   Unique els
-- no-equivocation t = unique-elections t []

-- ------------------------------------------------------------------------
-- -- The lifecycle theorem: in any refined trace from an empty environment,
-- -- a point that reached 'closureOffered' had an announcement, then a block
-- -- offer, then a txs offer, in that chronological order.

-- data Event : Set where
--   evAnnounce evBlockOffer evTxsOffer : Point → Event

-- -- Prepend a message's events onto a NEWEST-FIRST log.
-- eventsOf : ∀ {rs rs' : RState} → Msg rs rs' → List Event → List Event
-- eventsOf (MsgLeiosBlockAnnouncement a _ _) h = evAnnounce (announcedPoint a) ∷ h
-- eventsOf (MsgLeiosBlockOffer p _ _) h = evBlockOffer p ∷ h
-- eventsOf (MsgLeiosBlockTxsOffer p _) h = evTxsOffer p ∷ h
-- eventsOf _ h = h

-- -- The NEWEST-FIRST event log of a trace, prepended onto an older log.
-- collect : ∀ {rs rs' : RState} → Trace rs rs' → List Event → List Event
-- collect done h = h
-- collect (m ⨾ t) h = collect t (eventsOf m h)

-- -- Order-preserving containment.
-- data _⊑_ {A : Set} : List A → List A → Set where
--   stop : ∀ {ys} → [] ⊑ ys
--   skip : ∀ {xs y ys} → xs ⊑ ys → xs ⊑ (y ∷ ys)
--   take : ∀ {x xs ys} → xs ⊑ ys → (x ∷ xs) ⊑ (x ∷ ys)

-- -- What a phase promises about the (newest-first) log.
-- trail : Point → Phase → List Event
-- trail p announced = evAnnounce p ∷ []
-- trail p bodyOffered = evBlockOffer p ∷ evAnnounce p ∷ []
-- trail p closureOffered = evTxsOffer p ∷ evBlockOffer p ∷ evAnnounce p ∷ []

-- EntryOK : List Event → Point × Phase → Set
-- EntryOK h (p , ph) = trail p ph ⊑ h

-- Inv : Env → List Event → Set
-- Inv env h = All (EntryOK h) env

-- all-update :
--   {A : Set} {P : A → Set} {x y : A} {xs : List A} →
--   (m : x ∈ xs) → All P xs → P y → All P (update m y)
-- all-update (here _) (_ ∷ pxs) py = py ∷ pxs
-- all-update (there m) (px ∷ pxs) py = px ∷ all-update m pxs py

-- inv-ext : ∀ {env h e} → Inv env h → Inv env (e ∷ h)
-- inv-ext = All.map skip

-- sound :
--   ∀ {q els env q' els' env'} →
--   (t : Trace ((q , els , env)) ((q' , els' , env'))) →
--   ∀ {h} → Inv env h → Inv env' (collect t h)
-- sound done inv = inv
-- sound (MsgDone ⨾ t) inv = sound t inv
-- sound (MsgQuit ⨾ t) inv = sound t inv
-- sound (MsgCanceled ⨾ t) inv = sound t inv
-- sound (MsgLeiosNotificationRequestNext ⨾ t) inv = sound t inv
-- sound (MsgLeiosVotes _ _ ⨾ t) inv = sound t inv
-- sound (MsgLeiosBlockAnnouncement a _ (first _) ⨾ t) inv =
--   sound t (take stop ∷ inv-ext inv)
-- sound (MsgLeiosBlockAnnouncement a _ (again _) ⨾ t) inv =
--   sound t (inv-ext inv)
-- sound (MsgLeiosBlockOffer p _ m ⨾ t) inv =
--   sound t (all-update m (inv-ext inv) (take (All.lookup inv m)))
-- sound (MsgLeiosBlockTxsOffer p m ⨾ t) inv =
--   sound t (all-update m (inv-ext inv) (take (All.lookup inv m)))

-- -- THE LIFECYCLE PROPERTY. Reading the newest-first log right to left: an
-- -- announcement of the point came first, then the block offer, then the txs
-- -- offer. (The announcement event the trail points at is the point's FIRST;
-- -- further announcements of it may appear anywhere in the log.)
-- closure-lifecycle :
--   ∀ {q els env} →
--   (t : Trace ((StIdle , [] , [])) ((q , els , env))) →
--   ∀ {p} →
--   (p , closureOffered) ∈ env →
--   (evTxsOffer p ∷ evBlockOffer p ∷ evAnnounce p ∷ []) ⊑ collect t []
-- closure-lifecycle t m = All.lookup (sound t []) m
