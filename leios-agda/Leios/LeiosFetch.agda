-- The LeiosFetch mini-protocol: states, agency, messages (as the CDDL in
-- ouroboros-consensus-cardano/cddl/node-to-node/leiosfetch/leiosFetch.cddl
-- and LeiosFetch.Type specify them), and the codec's per-state byte limits.
module Leios.LeiosFetch where

open import Data.List.Base using (List)
open import Data.Nat.Base using (ℕ)

open import Leios.Constants
open import Leios.Messages using (Point; EndorserBlock; Bitmaps; Tx)
open import Leios.Protocol

-- Haskell's StIdle | StBusy (StBlock | StBlockTxs) | StDone, flattened.
data State : Set where
  StIdle StBlock StBlockTxs StDone : State

agency : State → Agency
agency StIdle = clientAgency
agency StBlock = serverAgency
agency StBlockTxs = serverAgency
agency StDone = nobodyAgency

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

FetchTrace : State → State → Set
FetchTrace = Trace Msg

-- Example of a well-typed run:
--   MsgLeiosBlockTxsRequest p bm ⨾ MsgLeiosBlockTxs txs ⨾ done
--     : FetchTrace StIdle StIdle
