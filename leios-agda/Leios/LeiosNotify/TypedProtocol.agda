-- The LeiosNotify mini-protocol: states, agency, messages (as the CDDL in
-- ouroboros-consensus-cardano/cddl/node-to-node/leiosnotify/leiosNotify.cddl
-- and LeiosNotify.Type specify them), and the codec's per-state byte limits.
module Leios.LeiosNotify.TypedProtocol where

open import Data.Nat.Base using (ℕ; suc; _≤_)
open import Data.Vec.Base using (Vec)

open import Leios.Constants
open import Leios.Messages using (ByteSize)
import Leios.Protocol as Protocol
open Protocol using (Agency; clientAgency; serverAgency; nobodyAgency; done; _⨾_)

-- Everything lives under ONE instantiation, so a qualified import gives
-- 'State'/'Msg'/'Trace' etc all through the SAME name, even though
-- 'State'/'agency'/'byteLimit' don't actually depend on the payload types
-- (announcement = header.header, the announcing ranking block's header, as
-- ChainSync sends it; vote = [announcing_rb_hash, voter_id, vote_signature];
-- their structure plays no role in the fetch property). 'Point' is ALSO a
-- parameter here, not fixed to 'Leios.Messages.Point', so that
-- HonestProtocol's 'lift' (which bridges this module's 'Msg' into its own,
-- generic over the SAME Point) can be instantiated consistently: the 'Spec'
-- instantiation below plugs in the real 'Leios.Messages.Point', while a
-- fully concrete instantiation (see HonestProtocol/Example.agda) swaps in a
-- computable stand-in instead.
module WithAnnouncement (Announcement Vote Point : Set) where
  data State : Set where
    StIdle StBusy StQuit StDone : State

  agency : State → Agency
  agency StIdle = clientAgency
  agency StBusy = serverAgency
  agency StQuit = serverAgency
  agency StDone = nobodyAgency

  -- LeiosNotify.Type.byteLimitsLeiosNotify; StDone is not an active state.
  byteLimit : State → ℕ
  byteLimit StIdle = smallByteLimit
  byteLimit StBusy = leiosNotifyMaxReplyBytes
  byteLimit StQuit = smallByteLimit
  byteLimit StDone = 0

  data Msg : State → State → Set where
    -- [0]
    MsgDone : Msg StQuit StDone
    -- [1]
    MsgQuit : Msg StIdle StQuit
    -- [2]
    MsgCanceled : Msg StBusy StIdle
    -- [3]
    MsgLeiosNotificationRequestNext : Msg StIdle StBusy
    -- [4, announcement]
    MsgLeiosBlockAnnouncement : Announcement → Msg StBusy StIdle
    -- [5, point, eb_size] — the size is the sender's own claim
    MsgLeiosBlockOffer : Point → ByteSize → Msg StBusy StIdle
    -- [6, point] — "I hold this EB's whole tx closure"; Leios.Properties
    -- takes this as the HoldsClosure premise of the fetch property
    MsgLeiosBlockTxsOffer : Point → Msg StBusy StIdle
    -- [7, [1*16 vote]] — nonempty, at most leiosNotifyMaxVotesPerMessage;
    -- the codec rejects more
    MsgLeiosVotes :
      ∀ {n} →
      suc n ≤ leiosNotifyMaxVotesPerMessage →
      Vec Vote (suc n) →
      Msg StBusy StIdle

  Trace : State → State → Set
  Trace = Protocol.Trace Msg

------------------------------------------------------------------------
-- The instantiation used by the rest of the project: Announcement/Vote stay
-- abstract (their structure plays no role in the fetch property); Point is
-- the real 'Leios.Messages.Point'.
postulate
  Announcement : Set
  Vote : Set

open import Leios.Messages using (Point)
open WithAnnouncement Announcement Vote Point public
