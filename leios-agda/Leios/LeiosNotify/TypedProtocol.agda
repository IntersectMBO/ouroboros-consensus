-- The LeiosNotify mini-protocol: states, agency, messages (as the CDDL in
-- ouroboros-consensus-cardano/cddl/node-to-node/leiosnotify/leiosNotify.cddl
-- and LeiosNotify.Type specify them), and the codec's per-state byte limits.
--
-- Purely generic: 'module With' is the whole file's content, parameterized
-- over the message payload types. Nothing here is instantiated by default --
-- the only instantiation lives in HonestProtocol/Example.agda, which supplies
-- computable stand-ins for everything, keeping that example small and fully
-- concrete. A later, Haskell-faithful (abstract) instantiation would live in
-- its own file, e.g. a future top-level 'LeiosNotify.agda'.
module Leios.LeiosNotify.TypedProtocol where

open import Data.Empty using (⊥)
open import Data.Nat.Base using (ℕ; suc; _≤_)
open import Data.Product using (_×_)
open import Data.Vec.Base using (Vec)

open import Leios.Constants
open import Leios.Messages using (ByteSize; Slot)
import Leios.Protocol as Protocol
open Protocol using (Agency; clientAgency; serverAgency; nobodyAgency; done; _⨾_)

-- 'State'/'agency'/'byteLimit' don't actually depend on the payload types
-- (announcement = header.header, the announcing ranking block's header, as
-- ChainSync sends it; vote = [announcing_rb_hash, voter_id, vote_signature];
-- their structure plays no role in the fetch property) -- they're nested
-- here anyway so a single instantiation gives 'X.State'/'X.Msg'/'X.Trace'
-- etc all through the SAME qualifier. 'EndorserBlockHash' is a parameter
-- (not fixed to 'Leios.Messages.Hash') so a concrete instantiation can plug
-- in a genuinely computable one. NOTE: 'Point' here is therefore a plain
-- 'Slot × EndorserBlockHash' PRODUCT, not literally 'Leios.Messages.Point'
-- (a record) -- isomorphic in content, but a different type; nothing
-- outside 'Leios.LeiosNotify.*' depends on it being the literal record.
module With (Announcement Vote EndorserBlockHash : Set) where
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

  -- Point = [slotno, eb_hash] (Leios.Messages's CDDL comment).
  Point : Set
  Point = Slot × EndorserBlockHash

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

  -- No message here ever carries a side-condition, so there is nothing to
  -- reject: 'Err = ⊥' makes 'fail' unusable, matching that.
  Trace : State → State → Set
  Trace = Protocol.Trace ⊥ Msg
