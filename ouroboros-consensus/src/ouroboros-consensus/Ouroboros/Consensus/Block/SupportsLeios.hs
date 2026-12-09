{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE OverloadedStrings #-}

-- | See 'BlockSupportsLeios'.
module Ouroboros.Consensus.Block.SupportsLeios
  ( ApplyEndorserBlockError (..)
  , BlockSupportsLeios (..)
  , LookupTxCache
  , defaultApplyEndorserBlock
  , defaultBlockLeiosCert
  , defaultLedgerAnnouncedLeiosPoint
  , defaultValidateEndorserBlock
  , ValidateEndorserBlockError (..)
  , ValidationSummary (..)
  , ValidationResult (..)
  , OnTxValidated
  , TxsTotals (..)
  , ValidationInfo (..)
  , WhetherContinue (..)
  ) where

import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Ledger.Binary (DecoderError (..))
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Typeable (Typeable, cast)
import Data.Word (Word64)
import Ouroboros.Consensus.Ledger.Basics
  ( ComputeLedgerEvents
  , LedgerConfig
  , LedgerResult
  , LedgerState
  )
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16)
import Ouroboros.Consensus.Ledger.Tables (ReadLedgerTables)
import Ouroboros.Consensus.Ledger.Tables.MapKind (DiffMK, EmptyMK)
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint
  , SerialisedEndorserBlock
  , TxHash
  )

-- | What a block and its ledger say about Leios.
class BlockSupportsLeios blk where
  -- | The Leios certificate the block contains, if any, which certifies the
  -- endorser block its predecessor announced.
  blockLeiosCert :: blk -> Maybe LeiosCert

  -- | The endorser block announced by the last block applied to reach this
  -- state, if any, as the ledger records it to check a certificate against.
  ledgerAnnouncedLeiosPoint :: LedgerState blk mk -> Maybe LeiosPoint

  -- | Apply the endorser block announced by the last block applied to reach
  -- this state, without validating its transactions: the certificate of the
  -- next block vouches for them.
  --
  -- The endorser block decodes in the era of the state, which is at the slot
  -- of the block that announced it. The action applies it, so a caller can
  -- bound the work. It yields the totals of its transactions too.
  --
  -- With 'ComputeLedgerEvents', the result carries the ledger events of the
  -- endorser block's transactions, such as deposits.
  applyEndorserBlock ::
    Monad m =>
    ComputeLedgerEvents ->
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    SerialisedEndorserBlock ->
    LedgerState blk EmptyMK ->
    m (Either ApplyEndorserBlockError (LedgerResult blk (LedgerState blk DiffMK), TxsTotals))

  -- | The totals of the transactions in the body of a block to determine
  -- throughput as a data and script rate. Only used for observability.
  blockTxsTotals :: blk -> TxsTotals
  blockTxsTotals _blk = mempty

  -- | Validate the endorser block the tip of the ledger state
  -- announced, to vote for it: check the block against what one may hold,
  -- then apply its transactions one after the other, as a block certifying it
  -- would, reapplying those validated before. Tells of each transaction once
  -- it validated, and goes on only if told so. Yields what it validated however
  -- it ends.
  --
  -- Unlike 'applyEndorserBlock', this takes no 'ComputeLedgerEvents': a vote
  -- needs only whether the endorser block is valid, not its ledger events.
  validateEndorserBlock ::
    Monad m =>
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    LookupTxCache m ->
    OnTxValidated m ->
    SerialisedEndorserBlock ->
    LedgerState blk EmptyMK ->
    m ValidationResult

  -- | Put the transactions of an endorser block into the body of the block
  -- that certifies it. This is the form node-to-client ChainSync sends.
  --
  -- Only for a block that certifies an endorser block: any transactions
  -- already in the body are replaced.
  --
  -- The header stays the same, so its body hash and body size don't match the
  -- body.
  --
  -- The transactions are decoded in the era of the block: an endorser block
  -- is always certified in the same era it was announced in. The protocol
  -- makes sure of it: crossing an era boundary marks a pending announcement
  -- as @AnnouncedInPreviousEra@ (the @TranslateProto@ instance of @Praos2@),
  -- and a header that then sets its certificate bit is invalid
  -- (@LeiosCertWithoutAnnouncement@). The @Praos2@ tests in @protocol-test@
  -- check both.
  --
  -- By default this returns 'Left', which suits block types that have no
  -- endorser blocks.
  inlineEndorserBlockTxs :: SerialisedEndorserBlock -> blk -> Either DecoderError blk
  inlineEndorserBlockTxs _serialised _blk =
    Left $ DecoderErrorCustom "EndorserBlock" "this block type has no endorser blocks"

  -- | For clients that run their own ledger: apply a block as node-to-client
  -- ChainSync sends it, in two steps, as the node does.
  --
  -- This is the first step: apply the endorser block's transactions from the
  -- block's body, and return the block without them. Then tick and apply that
  -- block, as usual.
  --
  -- With the hard fork combinator, a block that certifies nothing
  -- ('blockLeiosCert') comes back as it is, so a client can call this for
  -- every block.
  --
  -- The transactions are not checked against the announcement: the node
  -- already did, and node-to-client is a trusted local connection.
  --
  -- By default this returns 'Left', which suits block types that have no
  -- endorser blocks.
  applyInlinedEndorserBlockTxs ::
    Monad m =>
    ComputeLedgerEvents ->
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    blk ->
    LedgerState blk EmptyMK ->
    m (Either ApplyEndorserBlockError (LedgerResult blk (LedgerState blk DiffMK), blk))
  applyInlinedEndorserBlockTxs _evs _cfg _readTables _blk _st =
    pure $ Left NotSupportedApplyEndorserBlock

-- | The sizes of some transactions in each dimension of block capacity.
--
-- Cardano blocks before Conway total 'mempty', as we only gather this
-- throughput from Conway on.
--
-- TODO Total their reference script bytes too, which the ledger no longer
-- totals for a block outside its LEDGERS rule.
data TxsTotals = MkTxsTotals
  { totalTxs :: !Word64
  , totalTxBytes :: !Word64
  , totalTxExUnitsMem :: !Word64
  , totalTxExUnitsSteps :: !Word64
  }
  deriving (Eq, Show)

instance Semigroup TxsTotals where
  MkTxsTotals a b c d <> MkTxsTotals a' b' c' d' =
    MkTxsTotals (a + a') (b + b') (c + c') (d + d')

instance Monoid TxsTotals where
  mempty = MkTxsTotals 0 0 0 0

-- | How validating an endorser block ended, and what it validated until then.
data ValidationResult = MkValidationResult
  { validationError :: !(Maybe ValidateEndorserBlockError)
  -- ^ Why the endorser block is invalid.
  , validationSummary :: !ValidationSummary
  -- ^ Data about validated transactions. When validation failed with an error,
  -- this will still contain the partial summary up to that point.
  }
  deriving (Eq, Show)

-- | What validating an endorser block took.
data ValidationSummary = MkValidationSummary
  { summaryProtocolVersion :: !VersionWord16
  -- ^ The major protocol version the transactions were validated under.
  , summaryApplied :: !(IntMap TxHash)
  -- ^ The transactions validated in full, by offset.
  , summaryReapplied :: !Int
  -- ^ How many transactions were validated before, so only reapplied.
  }
  deriving (Eq, Show)

-- | Called with each transaction of an endorser block once it validated, to
-- tell whether to go on validating.
type OnTxValidated m = ValidationInfo -> m WhetherContinue

-- | How a transaction of an endorser block validated.
data ValidationInfo
  = -- | In full, as not validated before.
    Applied !TxHash
  | -- | Only reapplied, as validated before.
    Reapplied !TxHash
  deriving (Eq, Show)

-- | Whether to go on validating an endorser block.
data WhetherContinue = StopValidating | ContinueValidating
  deriving (Eq, Show)

-- | Why an endorser block cannot be applied.
data ApplyEndorserBlockError
  = -- | The endorser block does not decode.
    UndecodableEndorserBlock DecoderError
  | -- | The block type, or the era of the ledger state, has no endorser blocks.
    NotSupportedApplyEndorserBlock
  | -- | The block is from another era than the ledger state.
    BlockFromOtherEraApplyEndorserBlock
  deriving (Eq, Show)

-- | Why an endorser block is not one to vote for, as the block type tells.
data ValidateEndorserBlockError
  = forall e. (Eq e, Show e, Typeable e) => InvalidEndorserBlock e
  | -- | The block type, or the era of the ledger state, has no endorser blocks.
    NotSupportedValidateEndorserBlock
  | -- | The caller stopped validating before the end.
    ValidationStopped

instance Eq ValidateEndorserBlockError where
  InvalidEndorserBlock e == InvalidEndorserBlock e' = Just e == cast e'
  NotSupportedValidateEndorserBlock == NotSupportedValidateEndorserBlock = True
  ValidationStopped == ValidationStopped = True
  _ == _ = False

instance Show ValidateEndorserBlockError where
  showsPrec d (InvalidEndorserBlock e) =
    showParen (d > 10) $ showString "InvalidEndorserBlock " . showsPrec 11 e
  showsPrec _ NotSupportedValidateEndorserBlock = showString "NotSupportedValidateEndorserBlock"
  showsPrec _ ValidationStopped = showString "ValidationStopped"

-- | For each of the given transactions, in order, whether the node's tx cache
-- holds it as validated under the given major protocol version. The result is
-- as long as the given list.
--
-- A transaction the cache does not hold is validated in full.
type LookupTxCache m = VersionWord16 -> [TxHash] -> m [Bool]

-- | 'blockLeiosCert' for a block type that never contains a Leios certificate.
defaultBlockLeiosCert :: blk -> Maybe LeiosCert
defaultBlockLeiosCert _blk = Nothing

-- | 'ledgerAnnouncedLeiosPoint' for a block type without endorser blocks.
defaultLedgerAnnouncedLeiosPoint :: LedgerState blk mk -> Maybe LeiosPoint
defaultLedgerAnnouncedLeiosPoint _st = Nothing

-- | 'applyEndorserBlock' for a block type without endorser blocks.
defaultApplyEndorserBlock ::
  Monad m =>
  ComputeLedgerEvents ->
  LedgerConfig blk ->
  ReadLedgerTables m blk ->
  SerialisedEndorserBlock ->
  LedgerState blk EmptyMK ->
  m (Either ApplyEndorserBlockError (LedgerResult blk (LedgerState blk DiffMK), TxsTotals))
defaultApplyEndorserBlock _evs _cfg _readTables _serialised _st =
  pure $ Left NotSupportedApplyEndorserBlock

-- | 'validateEndorserBlock' for a block type without endorser blocks.
defaultValidateEndorserBlock ::
  Monad m =>
  LedgerConfig blk ->
  ReadLedgerTables m blk ->
  LookupTxCache m ->
  OnTxValidated m ->
  SerialisedEndorserBlock ->
  LedgerState blk EmptyMK ->
  m ValidationResult
defaultValidateEndorserBlock _cfg _readTables _lookup _onTxValidated _eb _st =
  pure $
    MkValidationResult
      (Just NotSupportedValidateEndorserBlock)
      (MkValidationSummary minBound IntMap.empty 0)
