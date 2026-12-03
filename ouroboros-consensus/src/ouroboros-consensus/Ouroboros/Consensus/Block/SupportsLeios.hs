{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE OverloadedStrings #-}

-- | See 'BlockSupportsLeios'.
module Ouroboros.Consensus.Block.SupportsLeios
  ( ApplyEndorserBlockError (..)
  , BlockSupportsLeios (..)
  , LookupTxCache
  , RecordTxCache
  , defaultApplyEndorserBlock
  , defaultBlockLeiosCert
  , defaultLedgerAnnouncedLeiosPoint
  , defaultValidateEndorserBlock
  , ValidateEndorserBlockError (..)
  , ValidationSummary (..)
  , WhetherContinue (..)
  ) where

import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Ledger.Binary (DecoderError (..))
import Data.IntMap.Strict (IntMap)
import Data.Typeable (Typeable, cast)
import Ouroboros.Consensus.Ledger.Basics (LedgerConfig, LedgerState)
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
  -- of the block that announced it.
  applyEndorserBlock ::
    Monad m =>
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    SerialisedEndorserBlock ->
    LedgerState blk EmptyMK ->
    m (Either ApplyEndorserBlockError (LedgerState blk DiffMK))

  -- | Put the transactions of an endorser block into the body of the block
  -- that certifies it. This is the form node-to-client ChainSync sends.
  --
  -- Only for a block that certifies an endorser block: any transactions
  -- already in the body are replaced.
  --
  -- The header stays the same, so its body hash and body size don't match the
  -- body.
  -- The transactions are decoded in the era of the block: an endorser block
  -- is always certified in the same era it was announced in.
  --
  -- By default this returns 'Left', which suits block types that have no
  -- endorser blocks.
  inlineEndorserBlockTxs :: SerialisedEndorserBlock -> blk -> Either DecoderError blk
  inlineEndorserBlockTxs _serialised _blk =
    Left $ DecoderErrorCustom "EndorserBlock" "this block type has no endorser blocks"

  -- | Validate the endorser block the tip of the ledger state
  -- announced, to vote for it: check the block against what one may hold,
  -- then apply its transactions one after the other, as a certificate for it
  -- would, reapplying those validated before. Asks before each transaction
  -- whether to continue, and records what it validated in full once it ends.
  validateEndorserBlock ::
    Monad m =>
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    LookupTxCache m ->
    RecordTxCache m ->
    m WhetherContinue ->
    SerialisedEndorserBlock ->
    LedgerState blk EmptyMK ->
    m (Either ValidateEndorserBlockError ValidationSummary)

-- | What validating a valid endorser block took.
data ValidationSummary = MkValidationSummary
  { summaryReapplied :: !Int
  -- ^ How many transactions were validated before, so only reapplied.
  , summaryValidated :: !Int
  -- ^ How many transactions were validated in full.
  }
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

-- | Which of the given transactions the node's tx cache holds as validated
-- under the given major protocol version.
--
-- A transaction the cache does not hold is validated in full.
type LookupTxCache m = VersionWord16 -> [TxHash] -> m [Bool]

-- | Record in the node's tx cache the transactions of the endorser block, by
-- offset, that were validated in full under a major protocol version.
type RecordTxCache m = VersionWord16 -> IntMap TxHash -> m ()

-- | 'blockLeiosCert' for a block type that never contains a Leios certificate.
defaultBlockLeiosCert :: blk -> Maybe LeiosCert
defaultBlockLeiosCert _blk = Nothing

-- | 'ledgerAnnouncedLeiosPoint' for a block type without endorser blocks.
defaultLedgerAnnouncedLeiosPoint :: LedgerState blk mk -> Maybe LeiosPoint
defaultLedgerAnnouncedLeiosPoint _st = Nothing

-- | 'applyEndorserBlock' for a block type without endorser blocks.
defaultApplyEndorserBlock ::
  Monad m =>
  LedgerConfig blk ->
  ReadLedgerTables m blk ->
  SerialisedEndorserBlock ->
  LedgerState blk EmptyMK ->
  m (Either ApplyEndorserBlockError (LedgerState blk DiffMK))
defaultApplyEndorserBlock _cfg _readTables _serialised _st =
  pure $ Left NotSupportedApplyEndorserBlock

-- | 'validateEndorserBlock' for a block type without endorser blocks.
defaultValidateEndorserBlock ::
  Monad m =>
  LedgerConfig blk ->
  ReadLedgerTables m blk ->
  LookupTxCache m ->
  RecordTxCache m ->
  m WhetherContinue ->
  SerialisedEndorserBlock ->
  LedgerState blk EmptyMK ->
  m (Either ValidateEndorserBlockError ValidationSummary)
defaultValidateEndorserBlock _cfg _readTables _lookup _record _whetherContinue _eb _st =
  pure $ Left NotSupportedValidateEndorserBlock
