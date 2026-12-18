-- Minimal typed-protocol scaffolding, mirroring Network.TypedProtocol.Core:
-- per-state agency and message-indexed transition traces.
module Leios.Protocol where

data Agency : Set where
  clientAgency serverAgency nobodyAgency : Agency

-- A sequence of protocol transitions from one state to another, which may
-- end EITHER successfully ('done', at the state reached) OR by ABORTING
-- with an error ('fail')
data Trace {S : Set} (Err : Set) (Msg : S → S → Set) : S → S → Set where
  done : ∀ {s} → Trace Err Msg s s
  fail : ∀ {s} → Err → Trace Err Msg s s
  _⨾_ : ∀ {s t u} → Msg s t → Trace Err Msg t u → Trace Err Msg s u

infixr 5 _⨾_

private
  module CounterTrace where
    open import Data.Nat.Base using (ℕ; suc; _≥_)
    open import Data.Nat.Properties using (m≤m+n)
    open import Data.Product using (Σ; _,_; _×_)

    data Msg : ℕ → ℕ → Set where
      inc : { s : ℕ } → Msg s (suc s)

    CounterTrace = Trace ℕ Msg

    count5Done : CounterTrace 0 5
    count5Done = inc ⨾ inc ⨾ inc ⨾ inc ⨾ inc ⨾ done

    count5Fail : CounterTrace 0 5
    count5Fail = inc ⨾ inc ⨾ inc ⨾ inc ⨾ inc ⨾ fail 5

    countAtLeast5Done : Σ ℕ (\n -> CounterTrace 0 n × n ≥ 5)
    countAtLeast5Done = 7 , ((inc ⨾ inc ⨾ inc ⨾ inc ⨾ inc ⨾ inc ⨾ inc ⨾ done) , m≤m+n 5 2)
