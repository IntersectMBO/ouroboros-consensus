-- A concrete instantiation of both TypedProtocol and HonestProtocol, built
-- on the SAME PRIMITIVES as HonestProtocol.agda's own 'With' -- an
-- announcement carries a slot, an issuer, the endorser block it names, and
-- its own identity (the ranking block it IS) -- just with computable
-- stand-ins for 'Issuer'/'Hash' instead of abstract parameters left open,
-- so this module can actually compute. 'ElectionId'/'Point' are NOT written
-- out here at all: 'HonestProtocol.With' derives them internally from
-- whatever 'Issuer'/'EndorserBlockHash' it's given, so there is nothing to
-- duplicate or get out of sync.
--
-- 'Typed'/'Honest' name the two instantiations directly: write a BARE
-- 'Typed.Trace' -- a plain message sequence with NO side-conditions at all,
-- since 'Typed.Msg's constructors carry none -- then run it through
-- 'Honest.lift' and check the result by 'refl'. This is the cleanest way to
-- present an example: there is nothing to hand-construct ANYWHERE, not even
-- the per-message proof obligations 'Honest.Msg's constructors would
-- otherwise demand -- 'lift' derives them all itself, replaying
-- 'insertAnnouncement'/'insertOffer'/'insertTxsOffer' message by message.
-- ('Honest.liftOrFail' additionally recovers the exact rejected message on
-- failure, as a genuine value rather than mere absence -- see
-- 'honestInvalidDuplicateAnnouncementTrace≡' below.)
--
-- 'State' (TypedProtocol and HonestProtocol alike) lives INSIDE each
-- module's 'With', so it is specific to the (Announcement, Vote, ...)
-- instantiation applied -- NOT shared across instantiations despite looking
-- identical. Everything here must therefore go through 'Typed.'/'Honest.'
-- (THIS instantiation), never through the bare file names
-- 'Leios.LeiosNotify.TypedProtocol'/'...HonestProtocol' (which, if ever
-- instantiated elsewhere, would denote a DIFFERENT, incompatible type).
module Leios.LeiosNotify.HonestProtocol.Example where

open import Data.List.Base using (List; []; _∷_)
open import Data.Maybe.Base using (Maybe; just; nothing)
import Data.Maybe.Base as Maybe
open import Data.Nat.Base using (ℕ)
open import Data.Nat.Properties using (_≟_)
open import Data.Product using (_×_; _,_; proj₁; proj₂)
open import Data.Unit.Base using (⊤)
open import Relation.Binary.PropositionalEquality using (_≡_; refl)

open import Leios.Messages using (Slot)
open import Leios.Protocol using (done; _⨾_; fail)
import Leios.LeiosNotify.TypedProtocol
import Leios.LeiosNotify.HonestProtocol

-- Computable stand-ins for the generic 'Issuer'/'EndorserBlockHash'/
-- 'RankingBlockHash' (the latter two both just 'HashExample' -- same role
-- 'Hash' plays for both in the real spec). 'Slot' is reused as-is -- it was
-- already concrete ('Leios.Messages.Slot = ℕ'), nothing to stand in for.
IssuerExample : Set
IssuerExample = ℕ

HashExample : Set
HashExample = ℕ

VoteExample : Set
VoteExample = ⊤

-- Mirrors HonestProtocol's abstract Announcement exactly: what the machine
-- reads off an announcing RB header is its slot, who issued it, the
-- endorser block it names, and its own identity (the ranking block it IS,
-- i.e. its own hash).
record AnnExample : Set where
  constructor mkAnn
  field
    slot : Slot
    issuer : IssuerExample
    endorserBlock : HashExample
    rankingBlock : HashExample

-- The UNREFINED layer: 'Typed.State'/'Typed.Msg'/'Typed.Trace'/'Typed.Point',
-- all for this (AnnExample, VoteExample, HashExample) triple -- 'Typed.Msg's
-- constructors carry no side-conditions at all.
module Typed =
  Leios.LeiosNotify.TypedProtocol.With AnnExample VoteExample HashExample

-- The REFINED layer, over the SAME triple: 'Honest.Msg's constructors each
-- demand a proof; 'Honest.lift' derives those proofs from a 'Typed.Trace'
-- instead of requiring them written out. 'ElectionId = Slot × IssuerExample'
-- and 'Point = Typed.Point' are derived INSIDE 'HonestProtocol.With' itself
-- -- nothing to write here beyond the four field projections and three
-- decidable-equality witnesses (all 'ℕ''s '_≟_', since every one of
-- 'RankingBlockHash'/'Issuer'/'EndorserBlockHash' is 'HashExample'/
-- 'IssuerExample' here). The repeat/equivocation check only ever compares
-- 'rankingBlock', matching the real 'Eq AnnouncingHeader' instance.
module Honest =
  Leios.LeiosNotify.HonestProtocol.With
    AnnExample IssuerExample HashExample HashExample VoteExample
    AnnExample.slot AnnExample.issuer AnnExample.endorserBlock AnnExample.rankingBlock
    _≟_ _≟_ _≟_

-- Two issuers; announcements are written inline below as 'mkAnn slot issuer
-- endorserBlock rankingBlock'. (7, alice, 100, _)/(7, alice, 101, _) share a
-- SLOT and ISSUER (same election) but differ in BOTH hashes (two genuinely
-- different signed headers naming two different EBs -- equivocation, over
-- TWO distinct points); (9, bob, 102, _) is a different election entirely.
alice bob : IssuerExample
alice = 1
bob = 2

------------------------------------------------------------------------

st0 st3 : Honest.State
st0 = Honest.mkState [] []
st3 =
  Honest.mkState
    ( ((7 , 100) , Honest.announced)
    ∷ ((7 , 101) , Honest.announced)
    ∷ ((9 , 102) , Honest.announced) ∷ [])
    ( ((7 , alice) , Honest.twoAnnouncements (mkAnn 7 alice 100 200) (mkAnn 7 alice 101 201))
    ∷ ((9 , bob) , Honest.oneAnnouncement (mkAnn 9 bob 102 202))
    ∷ [])

------------------------------------------------------------------------
-- VALID: equivocation. First sighting, then a genuine second (same
-- election, different RB -- equivocation evidence), then a disjoint
-- election's first sighting. No proof arguments anywhere -- 'Typed.Msg's
-- constructors don't carry any.
validEquivocation : Typed.Trace Typed.StIdle Typed.StDone
validEquivocation =
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (mkAnn 7 alice 101 201) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (mkAnn 9 bob 102 202) ⨾
  Typed.MsgQuit ⨾
  Typed.MsgDone ⨾
  done

-- 'lift' accepts it, landing on exactly 'st3' -- checked by 'refl', with
-- the refined trace witnessing it left unnamed ('Maybe.map proj₁' discards
-- it; we only assert that ONE exists, not which).
honestValidEquivocationSucceeds :
  Maybe.map proj₁ (Honest.lift validEquivocation st0) ≡ just st3
honestValidEquivocationSucceeds = refl

------------------------------------------------------------------------
-- INVALID: duplicate announcement. Re-sending (7, alice, 100, 200) verbatim after it is
-- already on file -- the EXACT same announcement, not a different one (that
-- would be equivocation, above). 'lift' fails at that exact message
-- (ErrRepeat has no refined constructor to produce), so
-- 'Honest.lift invalidDuplicateAnnouncement st0' computes to 'nothing'.
invalidDuplicateAnnouncement : Typed.Trace Typed.StIdle Typed.StIdle
invalidDuplicateAnnouncement =
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200) ⨾
  done

-- 'lift' just says "rejected" (checked the OLD way, by refl against
-- 'nothing' -- still works, still cheap when all you want is yes/no).
honestInvalidDuplicateAnnouncementRejected :
  Maybe.map proj₁ (Honest.lift invalidDuplicateAnnouncement st0) ≡ nothing
honestInvalidDuplicateAnnouncementRejected = refl

-- The FIRST announcement, (7, alice, 100, 200), succeeds, landing here. Shared by both
-- invalid scenarios below: each only gets ONE successful announcement in
-- before the rejected message.
stAfterFirstAnnouncement : Honest.State
stAfterFirstAnnouncement =
  Honest.mkState
    (((7 , 100) , Honest.announced) ∷ [])
    (((7 , alice) , Honest.oneAnnouncement (mkAnn 7 alice 100 200)) ∷ [])

-- 'liftOrFail' says MORE: not just that it's rejected, but WHERE -- here, at
-- 'StBusy' (not 'StIdle'!), because the repeat announcement is never even
-- attempted-and-undone; it's never processed at all. The trace up to that
-- point (RequestNext, then the one genuine announcement, then RequestNext)
-- is still right there in the returned value -- 'refl' both confirms the
-- reached state AND witnesses that some 'Honest.Trace' to it exists.
honestInvalidDuplicateAnnouncementStopsAt :
  proj₁ (Honest.liftOrFail invalidDuplicateAnnouncement st0) ≡
    (Typed.StBusy , stAfterFirstAnnouncement)
honestInvalidDuplicateAnnouncementStopsAt = refl

-- Here is the trace ITSELF -- the thing 'honestInvalidDuplicateAnnouncement-
-- StopsAt' only characterized by its endpoint. 'refl' against the fully
-- spelled-out term below is the most direct possible demonstration that
-- 'fail' really is sitting in there -- AND, now, WHICH message it was that
-- got rejected: a REQUEST, a genuine ANNOUNCEMENT (with its proof), another
-- REQUEST, then 'fail', carrying the exact 'Typed.MsgLeiosBlockAnnouncement
-- (7, alice, 100, 200)' that was attempted and bounced a second time -- not a comment, not
-- a type error, an actual, inspectable value.
honestInvalidDuplicateAnnouncementTrace :
  Honest.Trace (Typed.StIdle , st0) (Typed.StBusy , stAfterFirstAnnouncement)
honestInvalidDuplicateAnnouncementTrace =
  proj₂ (Honest.liftOrFail invalidDuplicateAnnouncement st0)

honestInvalidDuplicateAnnouncementTrace≡ :
  honestInvalidDuplicateAnnouncementTrace ≡
    Honest.MsgLeiosNotificationRequestNext ⨾
    Honest.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200) refl ⨾
    Honest.MsgLeiosNotificationRequestNext ⨾
    fail (Honest.mkError (Honest.rejected (Typed.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200))))
honestInvalidDuplicateAnnouncementTrace≡ = refl

------------------------------------------------------------------------
-- VALID: a full lifecycle on ONE point -- announce, offer its body, then
-- offer its txs closure.

stClosure : Honest.State
stClosure =
  Honest.mkState
    (((7 , 100) , Honest.closureOffered) ∷ [])
    (((7 , alice) , Honest.oneAnnouncement (mkAnn 7 alice 100 200)) ∷ [])

validOfferLifecycle : Typed.Trace Typed.StIdle Typed.StDone
validOfferLifecycle =
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockOffer (7 , 100) 0 ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockTxsOffer (7 , 100) ⨾
  Typed.MsgQuit ⨾
  Typed.MsgDone ⨾
  done

honestValidOfferLifecycleSucceeds :
  Maybe.map proj₁ (Honest.lift validOfferLifecycle st0) ≡ just stClosure
honestValidOfferLifecycleSucceeds = refl

------------------------------------------------------------------------
-- INVALID: txs-offer before body-offer. Offering a point's txs closure
-- before its body has ever been offered. This module specifies the STRICT
-- order (see HonestProtocol.agda's header comment on the implementation's
-- looser tolerance), so 'lift' fails at the txs-offer message.
invalidTxsBeforeBody : Typed.Trace Typed.StIdle Typed.StIdle
invalidTxsBeforeBody =
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockTxsOffer (7 , 100) ⨾
  done

honestInvalidTxsBeforeBodyRejected :
  Maybe.map proj₁ (Honest.lift invalidTxsBeforeBody st0) ≡ nothing
honestInvalidTxsBeforeBodyRejected = refl

-- Same shape as 'honestInvalidDuplicateAnnouncementStopsAt': the
-- announcement succeeds (landing on 'stAfterFirstAnnouncement' again -- the
-- same ONE successful announcement, same point), then the txs-offer is
-- rejected at 'StBusy' because the point is only 'announced', never
-- 'bodyOffered'.
honestInvalidTxsBeforeBodyStopsAt :
  proj₁ (Honest.liftOrFail invalidTxsBeforeBody st0) ≡
    (Typed.StBusy , stAfterFirstAnnouncement)
honestInvalidTxsBeforeBodyStopsAt = refl

honestInvalidTxsBeforeBodyTrace :
  Honest.Trace (Typed.StIdle , st0) (Typed.StBusy , stAfterFirstAnnouncement)
honestInvalidTxsBeforeBodyTrace = proj₂ (Honest.liftOrFail invalidTxsBeforeBody st0)

honestInvalidTxsBeforeBodyTrace≡ :
  honestInvalidTxsBeforeBodyTrace ≡
    Honest.MsgLeiosNotificationRequestNext ⨾
    Honest.MsgLeiosBlockAnnouncement (mkAnn 7 alice 100 200) refl ⨾
    Honest.MsgLeiosNotificationRequestNext ⨾
    fail (Honest.mkError (Honest.rejected (Typed.MsgLeiosBlockTxsOffer (7 , 100))))
honestInvalidTxsBeforeBodyTrace≡ = refl
