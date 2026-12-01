{-# LANGUAGE ExistentialQuantification #-}

-- | See 'BlockSupportsLeios'.
module Ouroboros.Consensus.Block.SupportsLeios
  ( ApplyEndorserBlockError (..)
  , BlockSupportsLeios (..)
  , EbValidation (..)
  , LookupTxCache
  , defaultApplyEndorserBlock
  , defaultBlockLeiosCert
  , defaultLedgerAnnouncedLeiosPoint
  , defaultValidateEndorserBlock
  , ValidateEndorserBlockError (..)
  ) where

import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Ledger.Binary (DecoderError)
import Data.Typeable (Typeable, cast)
import Ouroboros.Consensus.Ledger.Basics (LedgerConfig, LedgerState)
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16)
import Ouroboros.Consensus.Ledger.Tables (ReadLedgerTables)
import Ouroboros.Consensus.Ledger.Tables.MapKind (DiffMK, EmptyMK)
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint
  , SerialisedEndorserBlock
  , TxHash
  , TxOffset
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

  -- | Validate the endorser block the tip of the ledger state
  -- announced, to vote for it: check the block against what one may hold,
  -- then apply its transactions one after the other, as a certificate for it
  -- would, reapplying those validated before.
  --
  -- Only reading the ledger tables and the tx cache is monadic; the caller
  -- takes the steps of the result one at a time.
  validateEndorserBlock ::
    Monad m =>
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    LookupTxCache m ->
    SerialisedEndorserBlock ->
    LedgerState blk EmptyMK ->
    m EbValidation

-- | The steps of validating an endorser block, one per transaction, each
-- computed only when the caller forces it.
data EbValidation
  = -- | The next transaction was validated before, and reapplied.
    EbTxReapplied EbValidation
  | -- | The transaction at this offset was validated in full under this major
    -- protocol version.
    EbTxValidated !VersionWord16 !TxOffset !TxHash EbValidation
  | -- | All transactions applied, and the endorser block is one to vote for.
    EbAllTxsApplied
  | EbRejected !ValidateEndorserBlockError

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

instance Eq ValidateEndorserBlockError where
  InvalidEndorserBlock e == InvalidEndorserBlock e' = Just e == cast e'
  NotSupportedValidateEndorserBlock == NotSupportedValidateEndorserBlock = True
  _ == _ = False

instance Show ValidateEndorserBlockError where
  showsPrec d (InvalidEndorserBlock e) =
    showParen (d > 10) $ showString "InvalidEndorserBlock " . showsPrec 11 e
  showsPrec _ NotSupportedValidateEndorserBlock = showString "NotSupportedValidateEndorserBlock"

-- | Which of the given transactions the node's tx cache holds as validated
-- under the given major protocol version.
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
  SerialisedEndorserBlock ->
  LedgerState blk EmptyMK ->
  m EbValidation
defaultValidateEndorserBlock _cfg _readTables _lookupTxCache _eb _st =
  pure $ EbRejected NotSupportedValidateEndorserBlock
