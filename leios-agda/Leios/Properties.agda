-- THE PROPERTY. For every valid MsgLeiosBlockTxsRequest there must be a valid
-- MsgLeiosBlockTxs response: one that answers exactly the requested txs AND
-- fits the codec's byte limit for StBlockTxs — because a reply over that
-- limit costs the (honest) server its connection.
--
-- The theorem (blockTxsRequest-always-answerable) holds under one arithmetic
-- hypothesis, capCompatible:
--
--   msgFraming + maxEndorserBlockTxsSize + 7 * maxTxsPerEndorserBlock
--     ≤ leiosFetchBlockTxsByteLimit
--
-- where maxEndorserBlockTxsSize is the LEDGER PROTOCOL PARAMETER bounding the
-- total claimed tx bytes of an EB (checked on body arrival,
-- Client/Replies.hs processLeiosBlock), and maxTxsPerEndorserBlock is the
-- codec's bound on how many txs an EB can name. Nothing else at fetch time
-- bounds a single claimed tx size, so this is genuinely all we get to use.
--
--   * pre-env (260 kB): 7 + 260000 + 119994 = 380001 ≤ 550000 — module PreEnv.
--   * CIP-0164 (12 MB): 12120001 > 550000 — NO instantiation exists, and
--     module CIP-Counterexample exhibits the failure: an EB passing every
--     fetch-time check whose only honest reply exceeds the codec limit.
--
-- Everything below the parameter-free lemmas lives inside 'module With',
-- parameterized the same way 'Leios.Messages.With'/'Leios.LeiosFetch.With'
-- are -- it all references 'EndorserBlock'/'TxRef'/'Tx'/'Point', hence
-- 'Hash'. The parameter-free lemmas (generic over an arbitrary 'A : Set',
-- or pure 'ByteSize' arithmetic) don't, so they stay outside, usable
-- regardless of which 'Hash' a caller eventually picks.
module Leios.Properties where

open import Data.Bool.Base using (Bool; true; false; T)
open import Data.List.Base using (List; []; _∷_; map; length)
open import Data.Nat.ListAction using (sum)
open import Data.List.Relation.Binary.Pointwise using (Pointwise; []; _∷_)
open import Data.List.Relation.Unary.All using (All; []; _∷_)
open import Data.Nat.Base using (ℕ; zero; suc; _+_; _*_; _≤_; _<_; _≤ᵇ_; _<ᵇ_; z≤n; s≤s)
open import Data.Nat.Properties
  using
    ( ≤-refl
    ; ≤-trans
    ; +-commutativeSemigroup
    ; +-mono-≤
    ; +-monoʳ-≤
    ; *-monoʳ-≤
    ; *-suc
    ; m≤n+m
    ; n≤1+n
    ; ≤ᵇ⇒≤
    ; module ≤-Reasoning
    )
open import Algebra.Properties.CommutativeSemigroup +-commutativeSemigroup
  using (interchange)
open import Data.Product using (Σ; _×_; _,_; proj₁; proj₂)
open import Data.Unit.Base using (tt)
open import Data.Vec.Base using (Vec; []; _∷_)
open import Relation.Binary.PropositionalEquality
  using (_≡_; refl; sym; cong; cong₂)

open import Leios.Constants
open import Leios.Messages
  using (Bitmaps; WfBitmaps; select; maskOf; truePositions; txWireOverhead; txWireBytes)
import Leios.Messages
import Leios.LeiosFetch as Fetch

-----
-- Parameter-free lemmas: generic over an arbitrary 'A', or pure 'ByteSize'
-- arithmetic -- neither depends on 'Hash', so both stay outside 'With'.

private
  variable
    A : Set

sum-select-≤ :
  ∀ (f : A → ℕ) (m : List Bool) (xs : List A) →
  sum (map f (select m xs)) ≤ sum (map f xs)
sum-select-≤ f [] xs = z≤n
sum-select-≤ f (b ∷ m) [] = z≤n
sum-select-≤ f (true ∷ m) (x ∷ xs) = +-monoʳ-≤ (f x) (sum-select-≤ f m xs)
sum-select-≤ f (false ∷ m) (x ∷ xs) =
  ≤-trans (sum-select-≤ f m xs) (m≤n+m (sum (map f xs)) (f x))

length-select-≤ :
  ∀ (m : List Bool) (xs : List A) → length (select m xs) ≤ length xs
length-select-≤ [] xs = z≤n
length-select-≤ (b ∷ m) [] = z≤n
length-select-≤ (true ∷ m) (x ∷ xs) = s≤s (length-select-≤ m xs)
length-select-≤ (false ∷ m) (x ∷ xs) =
  ≤-trans (length-select-≤ m xs) (n≤1+n (length xs))

all-select :
  ∀ {P : A → Set} (m : List Bool) {xs : List A} →
  All P xs → All P (select m xs)
all-select [] pxs = []
all-select (b ∷ m) [] = []
all-select (true ∷ m) (px ∷ pxs) = px ∷ all-select m pxs
all-select (false ∷ m) (px ∷ pxs) = all-select m pxs

txWireOverhead-max : ∀ s → txWireOverhead s ≤ leiosFetchPerTxWireOverheadMax
txWireOverhead-max s with s <ᵇ 24 | s <ᵇ 256 | s <ᵇ 65536
... | true | _ | _ = s≤s (s≤s (s≤s z≤n))
... | false | true | _ = s≤s (s≤s (s≤s (s≤s z≤n)))
... | false | false | true = s≤s (s≤s (s≤s (s≤s (s≤s z≤n))))
... | false | false | false = ≤-refl

txWireBytes-max : ∀ s → txWireBytes s ≤ s + leiosFetchPerTxWireOverheadMax
txWireBytes-max s = +-monoʳ-≤ s (txWireOverhead-max s)

-----
-- Everything below depends on 'Hash' (via 'EndorserBlock'/'TxRef'/'Tx'/
-- 'Point'), so it lives in its own instantiation, same pattern as
-- 'Leios.Messages.With'/'Leios.LeiosFetch.With'. 'Fetch.byteLimit'/
-- 'Fetch.StBlockTxs' (referenced below) are Hash-INDEPENDENT -- they live
-- outside LeiosFetch's own 'With' -- so 'Fetch' is used unqualified-by-Hash
-- here, no instantiation of it needed.
module With (Hash : Set) where
  open Leios.Messages.With Hash

  -----
  -- Validity, matching what the implementation checks.

  -- A tx answers a reference iff its bytes hash to the reference's hash and
  -- take exactly the claimed size (Client/Replies.hs checkJobSize and
  -- checkJobCommitment; a mismatch costs the server its connection).
  Matches : TxRef → Tx → Set
  Matches r tx = (Tx.hash tx ≡ txHash r) × (Tx.size tx ≡ txSize r)

  -- What a node verifies about an EB body BEFORE it builds any fetch job for it
  -- (Client/Replies.hs processLeiosBlock and the codec's decodeListUpTo):
  --   * the sum of the claimed tx sizes is within the ledger's
  --     maxEndorserBlockTxsSize (the module's parameter here), and
  --   * the body names at most maxTxsPerEndorserBlock txs.
  -- NOTE deliberately absent: any bound on ONE claimed tx size. There is none
  -- in the implementation.
  record FetchValidEB (maxEndorserBlockTxsSize : ℕ) (eb : EndorserBlock) : Set where
    field
      txsSizeBound : sum (map txSize (refs eb)) ≤ maxEndorserBlockTxsSize
      txCountBound : length (refs eb) ≤ maxTxsPerEndorserBlock
  open FetchValidEB public

  -- The meaning of LeiosNotify's MsgLeiosBlockTxsOffer: the server holds, for
  -- every reference of the EB, a tx matching it. A node only requests txs from
  -- a peer that sent this offer.
  HoldsClosure : EndorserBlock → Set
  HoldsClosure eb = All (λ r → Σ Tx (Matches r)) (refs eb)

  -- The payload of a MsgLeiosBlockTxsRequest [3, point, bitmaps].
  record BlockTxsRequest : Set where
    field
      point : Point
      bitmaps : Bitmaps
  open BlockTxsRequest public

  -- The references a request selects from an EB, in offset order.
  requestedRefs : EndorserBlock → BlockTxsRequest → List TxRef
  requestedRefs eb req = select (maskOf (bitmaps req)) (refs eb)

  -- A valid request: well-formed bitmaps naming only offsets the EB has.
  ValidRequest : EndorserBlock → BlockTxsRequest → Set
  ValidRequest eb req =
    WfBitmaps (bitmaps req)
      × All (_< length (refs eb)) (truePositions (maskOf (bitmaps req)))

  -- A valid response: exactly the requested txs, in order, each matching its
  -- reference — and small enough that the codec does not kill the connection.
  ValidResponse : EndorserBlock → BlockTxsRequest → List Tx → Set
  ValidResponse eb req txs =
    Pointwise Matches (requestedRefs eb req) txs
      × msgLeiosBlockTxsBytes txs ≤ Fetch.byteLimit Fetch.StBlockTxs

  -- A server holding a matching tx for every selected reference yields a
  -- response list matching them pointwise.
  extract :
    ∀ {rs : List TxRef} →
    All (λ r → Σ Tx (Matches r)) rs →
    Σ (List Tx) (Pointwise Matches rs)
  extract [] = [] , []
  extract ((tx , m) ∷ hs) with extract hs
  ... | txs , ps = tx ∷ txs , m ∷ ps

  pw-sum :
    ∀ {rs : List TxRef} {txs : List Tx} →
    Pointwise Matches rs txs →
    sum (map Tx.size txs) ≡ sum (map txSize rs)
  pw-sum [] = refl
  pw-sum ((_ , sizeEq) ∷ ps) = cong₂ _+_ sizeEq (pw-sum ps)

  pw-length :
    ∀ {rs : List TxRef} {txs : List Tx} →
    Pointwise Matches rs txs →
    length txs ≡ length rs
  pw-length [] = refl
  pw-length (_ ∷ ps) = cong suc (pw-length ps)

  payload-bound :
    ∀ (ts : List Tx) →
    payloadBytes ts ≤ sum (map Tx.size ts) + leiosFetchPerTxWireOverheadMax * length ts
  payload-bound [] = z≤n
  payload-bound (t ∷ ts) = begin
    txWireBytes s + payloadBytes ts
      ≤⟨ +-mono-≤ (txWireBytes-max s) (payload-bound ts) ⟩
    (s + leiosFetchPerTxWireOverheadMax) + (Σts + leiosFetchPerTxWireOverheadMax * L)
      ≡⟨ interchange s leiosFetchPerTxWireOverheadMax Σts (leiosFetchPerTxWireOverheadMax * L) ⟩
    (s + Σts) + (leiosFetchPerTxWireOverheadMax + leiosFetchPerTxWireOverheadMax * L)
      ≡⟨ cong ((s + Σts) +_) (sym (*-suc leiosFetchPerTxWireOverheadMax L)) ⟩
    (s + Σts) + leiosFetchPerTxWireOverheadMax * suc L ∎
   where
    open ≤-Reasoning
    s = Tx.size t
    Σts = sum (map Tx.size ts)
    L = length ts

  -----
  -- The theorem, for any value of the ledger parameter that satisfies
  -- capCompatible.

  module WithParams
    (maxEndorserBlockTxsSize : ℕ)
    (capCompatible :
      leiosFetchMsgBlockTxsFramingBytes
        + (maxEndorserBlockTxsSize + leiosFetchPerTxWireOverheadMax * maxTxsPerEndorserBlock)
        ≤ leiosFetchBlockTxsByteLimit)
    where

    -- Any response that pointwise answers ANY selection of a fetch-valid EB's
    -- references fits the codec limit. Note this does not even need the request
    -- to be in range: a selection can only shrink the sum and the count.
    responseSizeOK :
      ∀ (eb : EndorserBlock) (m : List Bool) {txs : List Tx} →
      FetchValidEB maxEndorserBlockTxsSize eb →
      Pointwise Matches (select m (refs eb)) txs →
      msgLeiosBlockTxsBytes txs ≤ leiosFetchBlockTxsByteLimit
    responseSizeOK eb m {txs} vEB pw = begin
      leiosFetchMsgBlockTxsFramingBytes + payloadBytes txs
        ≤⟨ +-monoʳ-≤ leiosFetchMsgBlockTxsFramingBytes payloadStep ⟩
      leiosFetchMsgBlockTxsFramingBytes
        + (maxEndorserBlockTxsSize + leiosFetchPerTxWireOverheadMax * maxTxsPerEndorserBlock)
        ≤⟨ capCompatible ⟩
      leiosFetchBlockTxsByteLimit ∎
     where
      open ≤-Reasoning
      sel = select m (refs eb)
      payloadStep :
        payloadBytes txs
          ≤ maxEndorserBlockTxsSize + leiosFetchPerTxWireOverheadMax * maxTxsPerEndorserBlock
      payloadStep = begin
        payloadBytes txs
          ≤⟨ payload-bound txs ⟩
        sum (map Tx.size txs) + leiosFetchPerTxWireOverheadMax * length txs
          ≡⟨ cong₂ _+_ (pw-sum pw) (cong (leiosFetchPerTxWireOverheadMax *_) (pw-length pw)) ⟩
        sum (map txSize sel) + leiosFetchPerTxWireOverheadMax * length sel
          ≤⟨ +-mono-≤
               (sum-select-≤ txSize m (refs eb))
               (*-monoʳ-≤ leiosFetchPerTxWireOverheadMax (length-select-≤ m (refs eb))) ⟩
        sum (map txSize (refs eb)) + leiosFetchPerTxWireOverheadMax * length (refs eb)
          ≤⟨ +-mono-≤
               (txsSizeBound vEB)
               (*-monoʳ-≤ leiosFetchPerTxWireOverheadMax (txCountBound vEB)) ⟩
        maxEndorserBlockTxsSize + leiosFetchPerTxWireOverheadMax * maxTxsPerEndorserBlock ∎

    -- THE PROPERTY: for every valid MsgLeiosBlockTxsRequest against an EB that
    -- passed the fetch-time checks, a server that offered the closure
    -- (MsgLeiosBlockTxsOffer) can produce a valid MsgLeiosBlockTxs.
    blockTxsRequest-always-answerable :
      ∀ (eb : EndorserBlock) (req : BlockTxsRequest) →
      FetchValidEB maxEndorserBlockTxsSize eb →
      ValidRequest eb req →
      HoldsClosure eb →
      Σ (List Tx) (ValidResponse eb req)
    blockTxsRequest-always-answerable eb req vEB _ holds
      with extract (all-select (maskOf (bitmaps req)) holds)
    ... | txs , pw = txs , pw , responseSizeOK eb (maskOf (bitmaps req)) vEB pw

  -----
  -- Instantiation for the pre-env parameterization: 260 kB total claimed tx
  -- bytes per EB. 7 + (260000 + 7 * 17142) = 380001 ≤ 550000.
  module PreEnv = WithParams preEnvMaxEndorserBlockTxsSize (≤ᵇ⇒≤ _ _ tt)

  -----
  -- And why the hypothesis is NOT discharged by CIP-0164's 12 MB: an EB with a
  -- single claimed "tx" of 600000 bytes passes every fetch-time check, yet the
  -- only honest reply to the request for it takes 600014 bytes > 550000 — the
  -- codec kills the connection of whoever serves it. (In the implementation
  -- this request is formed: mkJobPool makes the oversized tx a solo job and
  -- batchTxsRequests makes a lone job its own over-cap request.)
  module CIP-Counterexample (h : Hash) where

    private
      falses : ∀ n → Vec Bool n
      falses zero = []
      falses (suc n) = false ∷ falses n

    claimedTx : TxRef
    claimedTx = mkTxRef h 600000

    eb : EndorserBlock
    eb = mkEB (claimedTx ∷ [])

    req : BlockTxsRequest
    req = record
      { point = mkPoint 0 h
      ; bitmaps = (0 , true ∷ falses 63) ∷ []
      }

    reply : Tx
    reply = mkTx 600000 h

    passesFetchChecks : FetchValidEB cipMaxEndorserBlockTxsSize eb
    passesFetchChecks = record
      { txsSizeBound = ≤ᵇ⇒≤ _ _ tt
      ; txCountBound = s≤s z≤n
      }

    answersTheRequest : Pointwise Matches (requestedRefs eb req) (reply ∷ [])
    answersTheRequest = (refl , refl) ∷ []

    butOverflowsTheCodecLimit :
      leiosFetchBlockTxsByteLimit < msgLeiosBlockTxsBytes (reply ∷ [])
    butOverflowsTheCodecLimit = ≤ᵇ⇒≤ _ _ tt
