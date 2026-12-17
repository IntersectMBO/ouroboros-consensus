-- Minimal typed-protocol scaffolding, mirroring Network.TypedProtocol.Core:
-- per-state agency and message-indexed transition traces.
module Leios.Protocol where

data Agency : Set where
  clientAgency serverAgency nobodyAgency : Agency

-- A sequence of protocol transitions from one state to another, which may
-- end EITHER successfully ('done', at the state reached) OR by ABORTING
-- with an error ('fail') -- a value-level alternative to a message simply
-- having no constructor: 'fail err' records that something was rejected,
-- and why, rather than leaving no trace at all. 'Err' is a type parameter
-- so a protocol with no failure notion (nothing can ever be rejected) can
-- instantiate it to '⊥', making 'fail' unusable there, same as today.
data Trace {S : Set} (Err : Set) (Msg : S → S → Set) : S → S → Set where
  done : ∀ {s} → Trace Err Msg s s
  _⨾_ : ∀ {s t u} → Msg s t → Trace Err Msg t u → Trace Err Msg s u
  fail : ∀ {s} → Err → Trace Err Msg s s

infixr 5 _⨾_
