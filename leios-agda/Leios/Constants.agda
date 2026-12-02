-- Every constant the LeiosNotify and LeiosFetch codecs and clients check
-- against, with its provenance in ouroboros-consensus (commit 02c70c5904).
--
-- The file is split into TRUE CONSTANTS (design choices and encoding facts,
-- stated as literals) and DERIVED PARAMETERS (calculated here exactly as the
-- implementation calculates them, so a change to a true constant propagates).
--
-- Only ONE size in this file is a ledger protocol parameter rather than a
-- hard-coded design constant: @maxEndorserBlockTxsSize@. It is therefore NOT
-- a definition here; Leios.Properties is parameterized by it, because the
-- property "every valid MsgLeiosBlockTxsRequest has a valid MsgLeiosBlockTxs
-- response" holds or fails depending on its value.
module Leios.Constants where

open import Data.Bool.Base using (if_then_else_)
open import Data.Nat.Base using (ℕ; _+_; _/_; _<ᵇ_)

------------------------------------------------------------------------
-- True constants
------------------------------------------------------------------------

-- Ouroboros.Network.Protocol.Limits.smallByteLimit (not Leios-specific).
smallByteLimit : ℕ
smallByteLimit = 65535

-- CBOR encoding facts (Leios.Types.cborIntBytesSize): the bytes an unsigned
-- integer takes in tight CBOR.
cborIntBytesSize : ℕ → ℕ
cborIntBytesSize n =
  if n <ᵇ 24 then 1 else (if n <ᵇ 256 then 2 else (if n <ᵇ 65536 then 3 else 5))

-- A CBOR-in-CBOR wrapper (#6.24) spends two bytes on the tag before the
-- byte-string header.
cborInCborTagBytes : ℕ
cborInCborTagBytes = 2

-- Blake2b-256 (Leios.Types: hashSize (Proxy @HASH)).
hashBytes : ℕ
hashBytes = 32

-- The largest byte size a claimed tx can have at all: sizes travel as
-- Word32 (eb_references, LeiosJob).
word32MaxBound : ℕ
word32MaxBound = 4294967295

-- Leios.Types.maxEndorserBlockBytesSize: design ceiling on an EB body (its
-- reference list), "derives from the design ceiling and not from the protocol
-- parameter, since the buffers it sizes are allocated before any ledger state
-- is in reach".
maxEndorserBlockBytesSize : ℕ
maxEndorserBlockBytesSize = 600000

-- LeiosFetch.Type.maxLeiosTxsRequestBytesSize: the most transaction bytes an
-- honest client asks for in one MsgLeiosBlockTxsRequest. "Its value is a
-- design choice; no protocol parameter bounds it."
leiosFetchMaxTxsRequestBytesSize : ℕ
leiosFetchMaxTxsRequestBytesSize = 500000

-- LeiosFetch.Type.byteLimitsLeiosFetch, SingBlock comment: a MsgLeiosBlock
-- adds at most ten bytes around the endorser block.
leiosFetchMsgBlockFramingBytes : ℕ
leiosFetchMsgBlockFramingBytes = 10

-- LeiosFetch.Type.byteLimitsLeiosFetch, withMargin comment: what a
-- MsgLeiosBlockTxs writes around its payload is at most seven bytes.
leiosFetchMsgBlockTxsFramingBytes : ℕ
leiosFetchMsgBlockTxsFramingBytes = 7

-- LeiosNotify.Type.maxLeiosVotesPerMessage
leiosNotifyMaxVotesPerMessage : ℕ
leiosNotifyMaxVotesPerMessage = 16

-- LeiosNotify.Type.maxLeiosNotifyReplyBytes, 1.5 KiB
leiosNotifyMaxReplyBytes : ℕ
leiosNotifyMaxReplyBytes = 1536

-- Constitution guardrail MTS-01 on the ledger's maxTxSize (context only; the
-- fetch path never checks a claimed tx size against it).
guardrailMaxTxSize : ℕ
guardrailMaxTxSize = 32768

-- Known values of the ledger parameter maxEndorserBlockTxsSize, for
-- instantiating Leios.Properties:
--   pre-env (book.play.dev.cardano.org environments-pre/leios): 260000
--   this repo's test Dijkstra genesis: 12582912 (12 MiB)
--   CIP-0164 S_EB-tx: 12 MB
preEnvMaxEndorserBlockTxsSize : ℕ
preEnvMaxEndorserBlockTxsSize = 260000

cipMaxEndorserBlockTxsSize : ℕ
cipMaxEndorserBlockTxsSize = 12000000

------------------------------------------------------------------------
-- Derived parameters, calculated as the implementation calculates them
------------------------------------------------------------------------

-- LeiosFetch.Type.byteLimitsLeiosFetch.withMargin: x + x / 10.
withMargin : ℕ → ℕ
withMargin x = x + x / 10

-- The codec's limit on a MsgLeiosBlockTxs (StBlockTxs branch): 550000. The
-- driver kills the connection when a reply exceeds it.
leiosFetchBlockTxsByteLimit : ℕ
leiosFetchBlockTxsByteLimit = withMargin leiosFetchMaxTxsRequestBytesSize

-- The codec's limit on a MsgLeiosBlock (StBlock branch): 600010.
leiosFetchBlockByteLimit : ℕ
leiosFetchBlockByteLimit = maxEndorserBlockBytesSize + leiosFetchMsgBlockFramingBytes

-- Leios.Types.sizeEndorserBlockReference (ByteSize32 0): the fewest bytes one
-- eb_references entry can take: bstr header + hash, then the size uint. 35.
minEbRefBytes : ℕ
minEbRefBytes = (cborIntBytesSize hashBytes + hashBytes) + cborIntBytesSize 0

-- Leios.Types.maxTxsPerEndorserBlock: 17142. The LeiosFetch codec rejects an
-- EB that names more txs than this before it allocates, so it also bounds how
-- many txs one request can select.
maxTxsPerEndorserBlock : ℕ
maxTxsPerEndorserBlock = maxEndorserBlockBytesSize / minEbRefBytes

-- The most bytes a MsgLeiosBlockTxs can spend around ONE tx payload: the
-- CBOR-in-CBOR tag plus the widest byte-string header a Word32-sized tx can
-- need. 7.
leiosFetchPerTxWireOverheadMax : ℕ
leiosFetchPerTxWireOverheadMax = cborInCborTagBytes + cborIntBytesSize word32MaxBound
