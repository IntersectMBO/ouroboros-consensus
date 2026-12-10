-- A concrete instantiation of both TypedProtocol and HonestProtocol, over
-- computable stand-ins (nats, or pairs of nats) for Announcement/Point/Vote.
-- 'Typed'/'Honest' name the two qualified instantiations directly, mirroring
-- how 'HonestProtocol.agda' itself relates them: write a BARE 'Typed.Trace'
-- -- a plain message sequence with NO side-conditions at all, since
-- 'Typed.Msg's constructors carry none -- then run it through 'Honest.lift'
-- and check the result by 'refl'. This is the cleanest way to present an
-- example: there is nothing to hand-construct ANYWHERE, not even the
-- per-message proof obligations 'Honest.Msg's constructors would otherwise
-- demand -- 'lift' derives them all itself, replaying 'insertAnnouncement'/
-- 'insertOffer'/'insertTxsOffer' message by message. (Building a
-- 'Honest.Trace' directly, supplying each proof by hand, works just as
-- well and type-checks the same way -- see the conversation that produced
-- this file for worked examples of that style -- but 'lift' is strictly
-- less to write.)
--
-- 'State' (TypedProtocol and HonestProtocol alike) lives INSIDE each
-- module's 'WithAnnouncement(s)', so it is specific to the (Announcement,
-- Vote, Point, ...) instantiation applied -- NOT shared across
-- instantiations despite looking identical. Everything here must therefore
-- go through 'Typed.'/'Honest.' (THIS instantiation), never through the
-- bare file names 'Leios.LeiosNotify.TypedProtocol'/'...HonestProtocol'
-- (which denote the project's OWN, abstract instantiation -- a different,
-- incompatible type).
module Leios.LeiosNotify.HonestProtocol.Example where

open import Data.List.Base using (List; []; _∷_)
open import Data.Maybe.Base using (Maybe; just)
import Data.Maybe.Base as Maybe
open import Data.Nat.Base using (ℕ)
open import Data.Nat.Properties using (_≟_)
open import Data.Product using (_×_; _,_; proj₁)
open import Data.Product.Properties using (≡-dec)
open import Data.Unit.Base using (⊤)
open import Relation.Binary.PropositionalEquality using (_≡_; refl)

open import Leios.Protocol using (done; _⨾_)
import Leios.LeiosNotify.TypedProtocol
import Leios.LeiosNotify.HonestProtocol

-- An election is just a nat (its slot, collapsed); an announcement is (its
-- election, a distinguishing nonce) -- standing in for "signed RB hash". A
-- point coincides with its election here (there is only ever one EB per
-- election in this toy model), so it is just a nat too. Votes are not
-- modeled by HonestProtocol yet, so their stand-in is just a placeholder.
Election : Set
Election = ℕ

Ann : Set
Ann = ℕ × ℕ

PointExample : Set
PointExample = ℕ

VoteExample : Set
VoteExample = ⊤

-- The UNREFINED layer: 'Typed.State'/'Typed.Msg'/'Typed.Trace', all for
-- this (Ann, VoteExample, PointExample) triple -- 'Typed.Msg's constructors
-- carry no side-conditions at all.
module Typed = Leios.LeiosNotify.TypedProtocol.WithAnnouncement Ann VoteExample PointExample

-- The REFINED layer, over the SAME triple: 'Honest.Msg's constructors each
-- demand a proof; 'Honest.lift' derives those proofs from a 'Typed.Trace'
-- instead of requiring them written out.
module Honest =
  Leios.LeiosNotify.HonestProtocol.WithAnnouncements
    Ann Election PointExample VoteExample proj₁ proj₁ (≡-dec _≟_ _≟_) _≟_ _≟_

-- Announcements are written inline below: (7 , 0)/(7 , 1) are election 7's
-- first RB and a SECOND, different RB (equivocation); (9 , 0) is a
-- different election entirely.

st0 st3 : Honest.State
st0 = Honest.mkState [] []
st3 =
  Honest.mkState
    ((7 , Honest.announced) ∷ (9 , Honest.announced) ∷ [])
    ( (7 , Honest.twoAnnouncements (7 , 0) (7 , 1))
    ∷ (9 , Honest.oneAnnouncement (9 , 0))
    ∷ [])

-- A BARE plain trace: first sighting, then a genuine second (equivocation),
-- then a disjoint election's first sighting. No proof arguments anywhere --
-- 'Typed.Msg's constructors don't carry any.
plainValid : Typed.Trace Typed.StIdle Typed.StDone
plainValid =
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (7 , 0) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (7 , 1) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (9 , 0) ⨾
  Typed.MsgQuit ⨾
  Typed.MsgDone ⨾
  done

-- 'lift' accepts it, landing on exactly 'st3' -- checked by 'refl', with
-- the refined trace witnessing it left unnamed ('Maybe.map proj₁' discards
-- it; we only assert that ONE exists, not which).
liftedValid : Maybe.map proj₁ (Honest.lift plainValid st0) ≡ just st3
liftedValid = refl

-- INVALID: re-sending (7 , 0) verbatim after it is already on file. This is
-- the duplicate case -- 'lift' fails at that exact message (ErrRepeat has no
-- refined constructor to produce), so 'Honest.lift plainRepeat st0' computes
-- to 'nothing'. Uncomment to see the compile error:
--
-- plainRepeat : Typed.Trace Typed.StIdle Typed.StIdle
-- plainRepeat =
--   Typed.MsgLeiosNotificationRequestNext ⨾
--   Typed.MsgLeiosBlockAnnouncement (7 , 0) ⨾
--   Typed.MsgLeiosNotificationRequestNext ⨾
--   Typed.MsgLeiosBlockAnnouncement (7 , 0) ⨾
--   done
--
-- liftedRepeat : Maybe.map proj₁ (Honest.lift plainRepeat st0) ≡ just st0
-- liftedRepeat = refl

------------------------------------------------------------------------
-- A full lifecycle on ONE point: announce, offer its body, then offer its
-- txs closure.

stClosure : Honest.State
stClosure =
  Honest.mkState
    ((7 , Honest.closureOffered) ∷ [])
    ((7 , Honest.oneAnnouncement (7 , 0)) ∷ [])

plainOfferLifecycle : Typed.Trace Typed.StIdle Typed.StDone
plainOfferLifecycle =
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockAnnouncement (7 , 0) ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockOffer 7 0 ⨾
  Typed.MsgLeiosNotificationRequestNext ⨾
  Typed.MsgLeiosBlockTxsOffer 7 ⨾
  Typed.MsgQuit ⨾
  Typed.MsgDone ⨾
  done

liftedOfferLifecycle :
  Maybe.map proj₁ (Honest.lift plainOfferLifecycle st0) ≡ just stClosure
liftedOfferLifecycle = refl

-- INVALID: offering a point's txs closure before its body has ever been
-- offered. This module specifies the STRICT order (see HonestProtocol.agda's
-- header comment on the implementation's looser tolerance), so 'lift' fails
-- at the txs-offer message. Uncomment to see the compile error:
--
-- plainTxsBeforeBody : Typed.Trace Typed.StIdle Typed.StIdle
-- plainTxsBeforeBody =
--   Typed.MsgLeiosNotificationRequestNext ⨾
--   Typed.MsgLeiosBlockAnnouncement (7 , 0) ⨾
--   Typed.MsgLeiosNotificationRequestNext ⨾
--   Typed.MsgLeiosBlockTxsOffer 7 ⨾
--   done
--
-- liftedTxsBeforeBody :
--   Maybe.map proj₁ (Honest.lift plainTxsBeforeBody st0) ≡ just st0
-- liftedTxsBeforeBody = refl
