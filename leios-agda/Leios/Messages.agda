-- The CDDL-level payload types shared by LeiosNotify and LeiosFetch
-- (ouroboros-consensus-cardano/cddl/node-to-node/{leiosnotify,leiosfetch}),
-- together with their size semantics: all a fetch client ever validates about
-- a transaction before it arrives is its hash and its claimed byte size, so
-- that is all we model of one.
module Leios.Messages where

open import Data.Bool.Base using (Bool; true; false)
open import Data.List.Base using (List; []; _∷_; _++_; map; length; replicate)
open import Data.Nat.Base using (ℕ; zero; suc; _+_; _*_; _∸_; _≤_; _<_; _<ᵇ_)
open import Data.Nat.ListAction using (sum)
open import Data.Product using (_×_; _,_)
open import Data.Vec.Base using (Vec; toList)

open import Leios.Constants

Slot : Set
Slot = ℕ

ByteSize : Set
ByteSize = ℕ

-- CDDL: bitmaps = { * uint .size 2 => uint .size 8 }
-- "Inspired by roaring bitmaps: 64-tx window index to 64-bit presence bitmaps";
-- the most significant bit names the first tx of the window. We model the
-- 64-bit word as 64 booleans, most significant bit first.
Bitmap64 : Set
Bitmap64 = Vec Bool 64

Bitmaps : Set
Bitmaps = List (ℕ × Bitmap64)

-- Wire well-formedness of bitmaps: CBOR map keys are distinct and the codec
-- insists on ascending order; each key fits uint .size 2.
data AscendingFrom : ℕ → Bitmaps → Set where
  [] : ∀ {w} → AscendingFrom w []
  cons :
    ∀ {w i bm rest} →
    w ≤ i →
    i < 65536 →
    AscendingFrom (suc i) rest →
    AscendingFrom w ((i , bm) ∷ rest)

WfBitmaps : Bitmaps → Set
WfBitmaps = AscendingFrom 0

-- Semantics of bitmaps: a selection mask over the EB's tx vector. The first
-- argument is the next window index not yet emitted; absent windows contribute
-- 64 false bits each.
maskOf : Bitmaps → List Bool
maskOf = go 0
 where
  go : ℕ → Bitmaps → List Bool
  go w [] = []
  go w ((i , bm) ∷ rest) =
    replicate (64 * (i ∸ w)) false ++ toList bm ++ go (suc i) rest

-- Apply a selection mask to a list. Mask positions beyond the list, and list
-- positions beyond the mask, select nothing.
select : ∀ {A : Set} → List Bool → List A → List A
select [] _ = []
select (_ ∷ _) [] = []
select (true ∷ m) (x ∷ xs) = x ∷ select m xs
select (false ∷ m) (x ∷ xs) = select m xs

-- The offsets a mask names, for stating that a request is within range.
truePositionsFrom : ℕ → List Bool → List ℕ
truePositionsFrom i [] = []
truePositionsFrom i (true ∷ bs) = i ∷ truePositionsFrom (suc i) bs
truePositionsFrom i (false ∷ bs) = truePositionsFrom (suc i) bs

truePositions : List Bool → List ℕ
truePositions = truePositionsFrom 0

-----
-- Wire size of a MsgLeiosBlockTxs, following the accounting in
-- LeiosFetch.Type.byteLimitsLeiosFetch's withMargin comment. Only the
-- per-ByteSize arithmetic; 'payloadBytes'/'msgLeiosBlockTxsBytes' (which walk
-- a 'List Tx') live inside 'With' below, since 'Tx' does.

-- CBOR-in-CBOR tag + byte-string header around one tx payload, derived from
-- the CBOR facts in Leios.Constants (3 under 24 B, 4 under 256 B, 5 under
-- 64 KiB, 7 beyond — the implementation's comment rounds the first up to 4).
txWireOverhead : ByteSize → ByteSize
txWireOverhead s = cborInCborTagBytes + cborIntBytesSize s

txWireBytes : ByteSize → ByteSize
txWireBytes s = s + txWireOverhead s

-- Everything below depends on 'Hash' (32-byte hashes: base.hash / eb_hash /
-- tx hash; only equality matters here) -- a parameter rather than a global
-- postulate, so a concrete instantiation (computable, with real decidable
-- equality) can plug in alongside the abstract one, the same pattern used by
-- 'Leios.LeiosNotify.TypedProtocol'/'HonestProtocol'.
module With (Hash : Set) where
  -- CDDL: point = [slotno, eb_hash]
  record Point : Set where
    constructor mkPoint
    field
      slot : Slot
      ebHash : Hash

  -- One dijkstra.eb_references entry: a tx hash and the CLAIMED byte size of
  -- that tx. The size is the EB producer's claim; nothing at fetch time checks
  -- it against the ledger's maxTxSize.
  record TxRef : Set where
    constructor mkTxRef
    field
      txHash : Hash
      txSize : ByteSize
  open TxRef public

  -- CDDL: endorser_block = #6.24(bytes .cbor dijkstra.eb_references)
  record EndorserBlock : Set where
    constructor mkEB
    field
      refs : List TxRef
  open EndorserBlock public

  -- CDDL: tx = #6.24(bytes .cbor dijkstra.block_transaction) — opaque bytes to
  -- LeiosFetch; the client checks only the hash and size of what arrives
  -- (Client/Replies.hs checkJobSize, checkJobCommitment).
  record Tx : Set where
    constructor mkTx
    field
      size : ByteSize
      hash : Hash

  payloadBytes : List Tx → ByteSize
  payloadBytes [] = 0
  payloadBytes (t ∷ ts) = txWireBytes (Tx.size t) + payloadBytes ts

  -- What the whole reply takes on the wire: at most 7 bytes of framing plus
  -- each tx with its per-tx header.
  msgLeiosBlockTxsBytes : List Tx → ByteSize
  msgLeiosBlockTxsBytes txs = leiosFetchMsgBlockTxsFramingBytes + payloadBytes txs
