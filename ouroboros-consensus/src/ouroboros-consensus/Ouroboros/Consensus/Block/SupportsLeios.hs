{-# LANGUAGE ExistentialQuantification #-}

-- | See 'BlockSupportsLeios'.
module Ouroboros.Consensus.Block.SupportsLeios
  ( ApplyEndorserBlockError (..)
  , BlockSupportsLeios (..)
  , BuildEndorserBlockError (..)
  , BuildResult (..)
  , LookupTxCache
  , defaultApplyEndorserBlock
  , defaultBlockLeiosCert
  , defaultBuildEndorserBlock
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
import Cardano.Ledger.Binary (DecoderError)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Typeable (Typeable, cast)
import Data.Word (Word64)
import Ouroboros.Consensus.Ledger.Basics (LedgerConfig, LedgerState, TickedLedgerState)
import Ouroboros.Consensus.Ledger.SupportsMempool (GenTx, Validated, VersionWord16)
import Ouroboros.Consensus.Ledger.Tables (ReadLedgerTables)
import Ouroboros.Consensus.Ledger.Tables.MapKind (DiffMK, EmptyMK, ValuesMK)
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
  -- of the block that announced it. Yields the totals of its transactions too.
  applyEndorserBlock ::
    Monad m =>
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    SerialisedEndorserBlock ->
    LedgerState blk EmptyMK ->
    m (Either ApplyEndorserBlockError (LedgerState blk DiffMK, TxsTotals))

  -- | The totals of the transactions in the body of a block, on the state it
  -- applies to with the values of its inputs.
  blockTxsTotals :: LedgerState blk ValuesMK -> blk -> TxsTotals
  blockTxsTotals _st _blk = mempty

  -- | Validate the endorser block the tip of the ledger state
  -- announced, to vote for it: check the block against what one may hold,
  -- then apply its transactions one after the other, as a block certifying it
  -- would, reapplying those validated before. Tells of each transaction once
  -- it validated, and goes on only if told so. Yields what it validated however
  -- it ends.
  validateEndorserBlock ::
    Monad m =>
    LedgerConfig blk ->
    ReadLedgerTables m blk ->
    LookupTxCache m ->
    OnTxValidated m ->
    SerialisedEndorserBlock ->
    LedgerState blk EmptyMK ->
    m ValidationResult

  -- | Build the endorser block that a block announces, on the ledger state
  -- after the block's own transactions: add the given transactions one after
  -- the other, leaving out those that no longer apply, until one would exceed
  -- a limit of the endorser block. Tells of each transaction once tried, and
  -- goes on only if told so. Yields what it added however it ends.
  --
  -- TODO The state must hold the inputs of all the given transactions, as the
  -- ledger's builder takes no more once started, so that transactions arriving
  -- later miss this endorser block. Take them in as they arrive once the
  -- builder can add to its UTxO.
  buildEndorserBlock ::
    Monad m =>
    LedgerConfig blk ->
    (Validated (GenTx blk) -> m WhetherContinue) ->
    [Validated (GenTx blk)] ->
    TickedLedgerState blk ValuesMK ->
    m (BuildResult blk)

-- | How building an endorser block ended, and what it added until then.
data BuildResult blk = MkBuildResult
  { buildError :: !(Maybe BuildEndorserBlockError)
  -- ^ Why building ended before the transactions or the limits did.
  , buildTxs :: ![Validated (GenTx blk)]
  -- ^ The transactions added, in order. When building ended with an error,
  -- these are the ones added up to that point.
  }

-- | Why building an endorser block ended early.
data BuildEndorserBlockError
  = -- | The block type, or the era of the ledger state, has no endorser blocks.
    NotSupportedBuildEndorserBlock
  | -- | The caller stopped building before the end.
    BuildingStopped
  deriving (Eq, Show)

-- | The sizes of some transactions in each dimension of block capacity.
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
  LedgerConfig blk ->
  ReadLedgerTables m blk ->
  SerialisedEndorserBlock ->
  LedgerState blk EmptyMK ->
  m (Either ApplyEndorserBlockError (LedgerState blk DiffMK, TxsTotals))
defaultApplyEndorserBlock _cfg _readTables _serialised _st =
  pure $ Left NotSupportedApplyEndorserBlock

-- | 'buildEndorserBlock' for a block type without endorser blocks.
defaultBuildEndorserBlock ::
  Monad m =>
  LedgerConfig blk ->
  (Validated (GenTx blk) -> m WhetherContinue) ->
  [Validated (GenTx blk)] ->
  TickedLedgerState blk ValuesMK ->
  m (BuildResult blk)
defaultBuildEndorserBlock _cfg _onTxTried _txs _st =
  pure $ MkBuildResult (Just NotSupportedBuildEndorserBlock) []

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
