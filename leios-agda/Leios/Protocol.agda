-- Minimal typed-protocol scaffolding, mirroring Network.TypedProtocol.Core:
-- per-state agency and message-indexed transition traces.
module Leios.Protocol where

data Agency : Set where
  clientAgency serverAgency nobodyAgency : Agency

-- A sequence of protocol transitions from one state to another.
-- @Trace Msg s t@ is a well-typed run of the mini-protocol: each message
-- must be sent from the state the previous one reached.
data Trace {S : Set} (Msg : S → S → Set) : S → S → Set where
  done : ∀ {s} → Trace Msg s s
  _⨾_ : ∀ {s t u} → Msg s t → Trace Msg t u → Trace Msg s u

infixr 5 _⨾_
