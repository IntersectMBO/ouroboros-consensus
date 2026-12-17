-- The LeiosFetch mini-protocol: states, agency, messages (as the CDDL in
-- ouroboros-consensus-cardano/cddl/node-to-node/leiosfetch/leiosFetch.cddl
-- and LeiosFetch.Type specify them), and the codec's per-state byte limits.
module Leios.LeiosFetch where

open import Data.Empty using (⊥)
open import Data.List.Base using (List)
open import Data.Nat.Base using (ℕ)

open import Leios.Constants
open import Leios.Messages using (Bitmaps)
import Leios.Messages
open import Leios.Protocol

-- Haskell's StIdle | StBusy (StBlock | StBlockTxs) | StDone, flattened.
-- Doesn't depend on the message payload types, so it stays outside --
-- shared by every instantiation of 'With' below, rather than forked per one.
data State : Set where
  StIdle StBlock StBlockTxs StDone : State

agency : State → Agency
agency StIdle = clientAgency
agency StBlock = serverAgency
agency StBlockTxs = serverAgency
agency StDone = nobodyAgency

-- LeiosFetch.Type.byteLimitsLeiosFetch: the driver tears the connection down
-- when a message arriving in a state exceeds that state's limit. This is the
-- limit the fetch property is about: a reply to a MsgLeiosBlockTxsRequest
-- must fit byteLimit StBlockTxs or the server loses the connection.
-- StDone is not an active state.
byteLimit : State → ℕ
byteLimit StIdle = smallByteLimit
byteLimit StBlock = leiosFetchBlockByteLimit
byteLimit StBlockTxs = leiosFetchBlockTxsByteLimit
byteLimit StDone = 0

-- 'Msg'/'FetchTrace'/the examples depend on 'Point'/'EndorserBlock'/'Tx'
-- (hence on 'Hash'), so they live here, parameterized the same way
-- 'Leios.Messages.With' is.
module With (Hash : Set) where
  open Leios.Messages.With Hash using (Point; EndorserBlock; Tx)

  data Msg : State → State → Set where
    -- [0]
    MsgDone : Msg StIdle StDone
    -- [1, point]
    MsgLeiosBlockRequest : Point → Msg StIdle StBlock
    -- [2, endorser_block]
    MsgLeiosBlock : EndorserBlock → Msg StBlock StIdle
    -- [3, point, bitmaps]
    MsgLeiosBlockTxsRequest : Point → Bitmaps → Msg StIdle StBlockTxs
    -- [4, tx_list]
    MsgLeiosBlockTxs : List Tx → Msg StBlockTxs StIdle

  -- No message here carries a side-condition (see the note below on
  -- FetchTrace only expressing the happy path), so there is nothing to
  -- reject: 'Err = ⊥' makes 'fail' unusable, matching that.
  FetchTrace : State → State → Set
  FetchTrace = Trace ⊥ Msg

  -- Every well-typed trace has this shape, since StIdle is the only state with
  -- branching (client agency; StBlock/StBlockTxs each have exactly one message
  -- back to StIdle, so once a request is sent the reply is forced):
  --
  --   trace ::= done                         -- nothing sent, connection kept
  --           | MsgDone ⨾ done                -- quit, no requests
  --           | round ⨾ trace                 -- one more round, then continue
  --   round ::= MsgLeiosBlockRequest p ⨾ MsgLeiosBlock eb ⨾ _
  --           | MsgLeiosBlockTxsRequest p bm ⨾ MsgLeiosBlockTxs txs ⨾ _
  --
  -- i.e. any finite interleaving of block-rounds and txs-rounds, for any points
  -- and in any order, optionally closed by MsgDone. The examples below are
  -- representative members of that family, not the whole (infinite) thing.

  -- One txs round, connection kept open.
  example1 : Point -> Bitmaps -> List Tx -> FetchTrace StIdle StIdle
  example1 p bm txs = MsgLeiosBlockTxsRequest p bm ⨾ MsgLeiosBlockTxs txs ⨾ done

  -- The empty trace: nothing sent yet, trivially well-typed.
  example2 : FetchTrace StIdle StIdle
  example2 = done

  -- The client quits without ever requesting anything.
  example3 : FetchTrace StIdle StDone
  example3 = MsgDone ⨾ done

  -- One EB-body round, connection kept open.
  example4 : Point → EndorserBlock → FetchTrace StIdle StIdle
  example4 p eb = MsgLeiosBlockRequest p ⨾ MsgLeiosBlock eb ⨾ done

  -- An EB-body round, then quit.
  example5 : Point → EndorserBlock → FetchTrace StIdle StDone
  example5 p eb = MsgLeiosBlockRequest p ⨾ MsgLeiosBlock eb ⨾ MsgDone ⨾ done

  -- A txs round, then quit.
  example6 : Point → Bitmaps → List Tx → FetchTrace StIdle StDone
  example6 p bm txs = MsgLeiosBlockTxsRequest p bm ⨾ MsgLeiosBlockTxs txs ⨾ MsgDone ⨾ done

  -- THE canonical real-world sequence (what leiosFetchLogicIteration actually
  -- drives): fetch an EB's body first, and only once its closure offer is held
  -- fetch its txs.
  example7 : Point → EndorserBlock → Bitmaps → List Tx → FetchTrace StIdle StIdle
  example7 p eb bm txs =
    MsgLeiosBlockRequest p ⨾ MsgLeiosBlock eb ⨾
    MsgLeiosBlockTxsRequest p bm ⨾ MsgLeiosBlockTxs txs ⨾ done

  -- Two txs rounds for the SAME point: batchTxsRequests splits one EB's whole
  -- closure into several requests, each within maxRequestBytesSize.
  example8 :
    Point → Bitmaps → List Tx → Bitmaps → List Tx → FetchTrace StIdle StIdle
  example8 p bm1 txs1 bm2 txs2 =
    MsgLeiosBlockTxsRequest p bm1 ⨾ MsgLeiosBlockTxs txs1 ⨾
    MsgLeiosBlockTxsRequest p bm2 ⨾ MsgLeiosBlockTxs txs2 ⨾ done

  -- Interleaved across two DIFFERENT points: the protocol has no notion of "one
  -- EB at a time" -- a client may request p2's body between two rounds that are
  -- both about p1.
  example9 :
    Point → Bitmaps → List Tx →
    Point → EndorserBlock →
    FetchTrace StIdle StIdle
  example9 p1 bm txs p2 eb =
    MsgLeiosBlockTxsRequest p1 bm ⨾ MsgLeiosBlockTxs txs ⨾
    MsgLeiosBlockRequest p2 ⨾ MsgLeiosBlock eb ⨾ done

  -- What is NOT a well-typed trace, and why: there is no Msg constructor from
  -- StBlock or StBlockTxs back to StDone, or to any "declined" state. A server
  -- that refuses a request (ExnLeiosUnknownBlockRequested /
  -- ExnLeiosUnknownTxsRequested in Server.hs) does not send a message at all --
  -- it throws, and the mini-protocol driver tears the connection down outside
  -- the Msg type entirely. So FetchTrace can only ever express the HAPPY PATH;
  -- "the connection was dropped mid-request" has no representation as a value
  -- of this type, by construction.
