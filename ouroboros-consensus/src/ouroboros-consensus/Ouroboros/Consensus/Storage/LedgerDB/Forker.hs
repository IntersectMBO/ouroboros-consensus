{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Ouroboros.Consensus.Storage.LedgerDB.Forker
  ( -- * Forker API
    ExceededRollback (..)
  , Forker (..)
  , ForkerKey (..)
  , GetForkerError (..)
  , RangeQuery (..)
  , RangeQueryPrevious (..)
  , Statistics (..)
  , forkerCurrentPoint
  , ledgerStateReadOnlyForker

    -- ** Read only
  , ReadOnlyForker (..)
  , ReadOnlyForker'
  , readOnlyForker

    -- ** Tracing
  , TraceForkerEvent (..)
  , TraceForkerEventWithKey (..)
  , ForkerWasCommitted (..)

    -- * Validation
  , AnnLedgerError (..)
  , AnnLedgerError'
  , ResolveBlock
  , ResolveEndorserBlock
  , ExnCannotApplyEndorserBlock (..)
  , applyEndorserBlockIfCertified
  , SuccessForkerAction (..)
  , ValidateArgs (..)
  , ValidateResult (..)
  , validate

    -- ** Tracing
  , PushGoal (..)
  , PushStart (..)
  , Pushing (..)
  , TraceValidateEvent (..)
  ) where

import Control.Monad.Except
  ( runExcept
  )
import Data.Kind
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word
import GHC.Generics
import NoThunks.Class
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Config (configBlock, configLedger)
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory (hardForkSummary))
import qualified Ouroboros.Consensus.HardFork.History.Qry as Qry
import Ouroboros.Consensus.HeaderValidation
  ( AnnTip (..)
  , HeaderState (..)
  , HeaderWithTime (..)
  , annTipHash
  , certRbInfo
  )
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsProtocol
  ( LedgerSupportsProtocol
  , leiosLedgerViewAtTip
  )
import Ouroboros.Consensus.Ledger.Tables.Utils
  ( emptyLedgerTables
  , forgetLedgerTables
  , prependDiffs
  )
import Ouroboros.Consensus.Leios.Types (LeiosPoint, SerialisedEndorserBlock)
import Ouroboros.Consensus.Storage.ChainDB.Impl.BlockCache
import qualified Ouroboros.Consensus.Storage.ChainDB.Impl.BlockCache as BlockCache
import Ouroboros.Consensus.Util.CallStack
import Ouroboros.Consensus.Util.Enclose
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.AnchoredFragment (AnchoredFragment)
import qualified Ouroboros.Network.AnchoredFragment as AF

{-------------------------------------------------------------------------------
  Forker
-------------------------------------------------------------------------------}

-- | An independent handle to a point in the LedgerDB, which can be advanced to
-- evaluate forks in the chain.
-- TODO @js split l in l blk
type Forker :: (Type -> Type) -> Type -> Type
data Forker m blk = Forker
  { forkerClose :: !(m ())
  -- ^ Close the current forker (idempotent).
  --
  -- Other functions on forkers should throw a 'ClosedForkError' once the
  -- forker is closed.
  --
  -- Note: always use this functions before the forker is forgotten!
  -- Otherwise, cleanup of (on-disk) state might not be prompt or guaranteed.
  --
  -- This function should release any resources that are held by the forker,
  -- and not by the LedgerDB.
  , -- Queries

    forkerReadTables :: !(ReadLedgerTables m blk)
  -- ^ Read ledger tables from disk.
  , forkerRangeReadTables ::
      !(RangeQueryPrevious blk -> m (LedgerTables blk ValuesMK, Maybe (TxIn blk)))
  -- ^ Range-read ledger tables from disk.
  --
  -- This range read will return as many values as the 'QueryBatchSize' that was
  -- passed when opening the LedgerDB.
  --
  -- The second component of the returned tuple is the maximal key found by the
  -- forker. This is only necessary because some backends have a different
  -- sorting for the keys than the order defined in Haskell.
  --
  -- The last key retrieved is part of the map too. It is intended to be fed
  -- back into the next iteration of the range read. If the function returns
  -- Nothing, it means the read returned no results, or in other words, we
  -- reached the end of the ledger tables.
  , forkerGetLedgerState :: !(STM m (ExtLedgerState blk EmptyMK))
  -- ^ Get the full ledger state without tables.
  --
  -- If an empty ledger state is all you need, use 'getVolatileTip',
  -- 'getImmutableTip', or 'getPastLedgerState' instead of using a 'Forker'.
  , forkerReadStatistics :: !(m Statistics)
  -- ^ Get statistics about the current state of the handle if possible.
  --
  -- Returns 'Nothing' if the implementation is backed by @lsm-tree@.
  , -- Updates

    forkerPush :: !(ExtLedgerState blk DiffMK -> m ())
  -- ^ Advance the fork handle by pushing a new ledger state to the tip of the
  -- current fork.
  , forkerCommit :: !(STM m (m ()))
  -- ^ Commit the fork, which was constructed using 'forkerPush', as the
  -- current version of the LedgerDB.
  --
  -- Returns an IO action that has to be run on cleanup. It closes the orphaned
  -- resources from the LedgerDB.
  }
  deriving Generic
  deriving NoThunks via OnlyCheckWhnf (Forker m blk)

-- | An identifier for a 'Forker'. See 'ldbForkers'.
newtype ForkerKey = ForkerKey Word16
  deriving stock (Show, Eq, Ord)
  deriving newtype (Enum, NoThunks, Num)

type instance HeaderHash (Forker m blk) = HeaderHash blk

instance
  ( IsLedger LedgerState blk
  , MonadSTM m
  ) =>
  GetTipSTM m (Forker m blk)
  where
  getTipSTM forker = castPoint . getTip <$> forkerGetLedgerState forker

data RangeQueryPrevious l = NoPreviousQuery | PreviousQueryWasFinal | PreviousQueryWasUpTo (TxIn l)

data RangeQuery l = RangeQuery
  { rqPrev :: !(RangeQueryPrevious l)
  , rqCount :: !Int
  }

-- | This type captures the size of the ledger tables at a particular point in
-- the LedgerDB.
--
-- This is for now the only metric that was requested from other components, but
-- this type might be augmented in the future with more statistics.
newtype Statistics = Statistics
  { ledgerTableSize :: Int
  }

-- | Errors that can be thrown while acquiring forkers.
data GetForkerError
  = -- | The requested point was not found in the LedgerDB, but the point is
    -- recent enough that the point is not in the immutable part of the chain,
    -- i.e. it belongs to an unselected fork.
    PointNotOnChain
  | -- | The requested point was not found in the LedgerDB because the point
    -- older than the immutable tip.
    PointTooOld !(Maybe ExceededRollback)
  deriving (Show, Eq)

-- | Exceeded maximum rollback supported by the current ledger DB state
--
-- Under normal circumstances this will not arise. It can really only happen
-- in the presence of data corruption (or when switching to a shorter fork,
-- but that is disallowed by all currently known Ouroboros protocols).
--
-- Records both the supported and the requested rollback.
data ExceededRollback = ExceededRollback
  { rollbackMaximum :: Word64
  , rollbackRequested :: Word64
  }
  deriving (Show, Eq)

forkerCurrentPoint ::
  (IsLedger LedgerState blk, Functor (STM m)) =>
  Proxy blk ->
  Forker m blk ->
  STM m (Point blk)
forkerCurrentPoint _ forker =
  castPoint
    . getTip
    <$> forkerGetLedgerState forker

ledgerStateReadOnlyForker ::
  IOLike m => ReadOnlyForker' m blk -> ReadOnlyForker m LedgerState blk
ledgerStateReadOnlyForker frk =
  ReadOnlyForker
    { roforkerClose = roforkerClose
    , roforkerReadTables = roforkerReadTables
    , roforkerRangeReadTables = roforkerRangeReadTables
    , roforkerGetLedgerState = ledgerState <$> roforkerGetLedgerState
    , roforkerReadStatistics = roforkerReadStatistics
    }
 where
  ReadOnlyForker
    { roforkerClose
    , roforkerReadTables
    , roforkerRangeReadTables
    , roforkerGetLedgerState
    , roforkerReadStatistics
    } = frk

{-------------------------------------------------------------------------------
  Read-only forkers
-------------------------------------------------------------------------------}

-- | Read-only 'Forker'.
--
-- These forkers are not allowed to commit. They are used everywhere except in
-- Chain Selection. In particular they are now used in:
--
-- - LocalStateQuery server, via 'getReadOnlyForkerAtPoint'
--
-- - Forging loop.
--
-- - Mempool.
--
-- Forker needs to be able to commit a chain to the LedgerDB, hence it is
-- monomorphized to ExtLedgerState. A ReadOnlyForker, however, can exist at
-- LedgerState.
type ReadOnlyForker :: (Type -> Type) -> StateKind -> Type -> Type
data ReadOnlyForker m l blk = ReadOnlyForker
  { roforkerClose :: !(m ())
  -- ^ See 'forkerClose'
  , roforkerReadTables :: !(ReadLedgerTables m blk)
  -- ^ See 'forkerReadTables'
  , roforkerRangeReadTables ::
      !(RangeQueryPrevious blk -> m (LedgerTables blk ValuesMK, Maybe (TxIn blk)))
  -- ^ See 'forkerRangeReadTables'.
  , roforkerGetLedgerState :: !(STM m (l blk EmptyMK))
  -- ^ See 'forkerGetLedgerState'
  , roforkerReadStatistics :: !(m Statistics)
  -- ^ See 'forkerReadStatistics'
  }
  deriving Generic

instance NoThunks (ReadOnlyForker m l blk) where
  wNoThunks _ _ = pure Nothing
  showTypeOf _ = "ReadOnlyForker"

type instance HeaderHash (ReadOnlyForker m l) = HeaderHash l

type ReadOnlyForker' m blk = ReadOnlyForker m ExtLedgerState blk

readOnlyForker :: Forker m blk -> ReadOnlyForker m ExtLedgerState blk
readOnlyForker forker =
  ReadOnlyForker
    { roforkerClose = forkerClose forker
    , roforkerReadTables = forkerReadTables forker
    , roforkerRangeReadTables = forkerRangeReadTables forker
    , roforkerGetLedgerState = forkerGetLedgerState forker
    , roforkerReadStatistics = forkerReadStatistics forker
    }

{-------------------------------------------------------------------------------
  Validation
-------------------------------------------------------------------------------}

data ValidateArgs m blk = ValidateArgs
  { resolve :: !(ResolveBlock m blk)
  -- ^ How to retrieve blocks from headers
  , resolveEndorserBlock :: !(ResolveEndorserBlock m)
  -- ^ How to retrieve the endorser blocks that blocks certify
  , validateConfig :: !(LedgerCfg ExtLedgerState blk)
  -- ^ The config
  , addPrevApplied :: !([RealPoint blk] -> STM m ())
  -- ^ How to add a previously applied block to the set of known blocks
  , prevApplied :: !(STM m (Set (RealPoint blk)))
  -- ^ Get the current set of previously applied blocks
  , withForkerAtFromTip ::
      !(forall r. Word64 -> (Forker m blk -> m r) -> m (Either GetForkerError r))
  -- ^ Create a forker from the tip
  , onSuccess :: !(SuccessForkerAction m blk)
  -- ^ Continuation to run when the validation was successful
  , trace :: !(TraceValidateEvent blk -> m ())
  -- ^ A tracer for validate events
  , blockCache :: BlockCache blk
  -- ^ The block cache
  , numRollbacks :: Word64
  -- ^ How many blocks to roll back before applying the blocks
  , hdrs :: NonEmpty (Header blk)
  -- ^ The headers we want to apply
  }

validate ::
  forall m blk.
  ( IOLike m
  , HasCallStack
  , ApplyBlock ExtLedgerState blk
  , LedgerSupportsProtocol blk
  , HasHardForkHistory blk
  , BlockSupportsLeios blk
  ) =>
  ComputeLedgerEvents ->
  ValidateArgs m blk ->
  m (ValidateResult ExtLedgerState blk)
validate evs args = do
  aps <- mkAps <$> atomically prevApplied
  res <-
    rewrap
      <$> switch
        withForkerAtFromTip
        evs
        validateConfig
        numRollbacks
        trace
        aps
        resolve
        resolveEndorserBlock
        onSuccess
  atomically $ addPrevApplied (validBlockPoints res (map headerRealPoint $ NE.toList hdrs))
  pure res
 where
  ValidateArgs
    { resolve
    , resolveEndorserBlock
    , validateConfig
    , addPrevApplied
    , prevApplied
    , withForkerAtFromTip
    , trace
    , blockCache
    , numRollbacks
    , hdrs
    , onSuccess
    } = args

  rewrap ::
    Either
      GetForkerError
      (Either (AnnLedgerError ExtLedgerState blk) (AnchoredFragment (HeaderWithTime blk))) ->
    ValidateResult ExtLedgerState blk
  rewrap (Right (Left e)) = ValidateLedgerError e
  rewrap (Left (PointTooOld (Just e))) = ValidateExceededRollBack e
  rewrap (Left _) = error "Unreachable, validating will always rollback from the tip"
  rewrap (Right (Right validated)) = ValidateSuccessful validated

  mkAps ::
    Set (RealPoint blk) ->
    NonEmpty (Header blk, Ap m ExtLedgerState blk)
  mkAps prev =
    NE.map
      ( \hdr ->
          (,) hdr $ case ( Set.member (headerRealPoint hdr) prev
                         , BlockCache.lookup (headerHash hdr) blockCache
                         ) of
            (False, Nothing) -> ApplyRef (headerRealPoint hdr)
            (True, Nothing) -> ReapplyRef (headerRealPoint hdr)
            (False, Just blk) -> ApplyVal blk
            (True, Just blk) -> ReapplyVal blk
      )
      hdrs

  -- \| Based on the 'ValidateResult', return the hashes corresponding to
  -- valid blocks.
  validBlockPoints :: ValidateResult ExtLedgerState blk -> [RealPoint blk] -> [RealPoint blk]
  validBlockPoints = \case
    ValidateExceededRollBack _ -> const []
    ValidateSuccessful _ -> id
    ValidateLedgerError e -> takeWhile (/= annLedgerErrRef e)

-- | Switch to a fork by rolling back a number of blocks and then pushing the
-- new blocks.
switch ::
  ( ApplyBlock ExtLedgerState blk
  , MonadSTM m
  , MonadThrow m
  , LedgerSupportsProtocol blk
  , HasHardForkHistory blk
  , BlockSupportsLeios blk
  ) =>
  (forall r. Word64 -> (Forker m blk -> m r) -> m (Either GetForkerError r)) ->
  ComputeLedgerEvents ->
  LedgerCfg ExtLedgerState blk ->
  -- | How many blocks to roll back
  Word64 ->
  (TraceValidateEvent blk -> m ()) ->
  -- | New blocks to apply, with their headers
  NonEmpty (Header blk, Ap m ExtLedgerState blk) ->
  ResolveBlock m blk ->
  ResolveEndorserBlock m ->
  SuccessForkerAction m blk ->
  m
    ( Either
        GetForkerError
        (Either (AnnLedgerError ExtLedgerState blk) (AnchoredFragment (HeaderWithTime blk)))
    )
switch withForkerAtFromTip evs cfg numRollbacks trace newBlocks doResolve doResolveEb onSuccess = do
  withForkerAtFromTip numRollbacks $ \fo -> do
    let start = PushStart . toRealPoint . snd . NE.head $ newBlocks
        goal = PushGoal . toRealPoint . snd . NE.last $ newBlocks
    ePush <-
      applyThenPushMany
        (trace . StartedPushingBlockToTheLedgerDb start goal)
        (\pt totals -> trace $ AppliedBlockTotals pt totals)
        evs
        cfg
        (NE.toList newBlocks)
        fo
        doResolve
        doResolveEb
    case ePush of
      Left err -> pure (Left err)
      Right validated -> do
        applySuccessForkerAction onSuccess validated fo
        pure (Right validated)

{-------------------------------------------------------------------------------
  Apply blocks
-------------------------------------------------------------------------------}

-- | 'Ap' is used to pass information about blocks to ledger DB updates
--
-- The constructors provide answers to two questions:
--
--     1. Are we passing the block by value or by reference?
--
--     2. Are we applying or reapplying the block?
type Ap :: (Type -> Type) -> StateKind -> Type -> Type
data Ap m l blk where
  ReapplyVal :: blk -> Ap m l blk
  ApplyVal :: blk -> Ap m l blk
  ReapplyRef :: RealPoint blk -> Ap m l blk
  ApplyRef :: RealPoint blk -> Ap m l blk

toRealPoint :: HasHeader blk => Ap m l blk -> RealPoint blk
toRealPoint (ReapplyVal blk) = blockRealPoint blk
toRealPoint (ApplyVal blk) = blockRealPoint blk
toRealPoint (ReapplyRef rp) = rp
toRealPoint (ApplyRef rp) = rp

-- | Apply blocks to the given forker
applyBlock ::
  forall m blk.
  (ApplyBlock ExtLedgerState blk, BlockSupportsLeios blk, MonadSTM m, MonadThrow m) =>
  ComputeLedgerEvents ->
  LedgerCfg ExtLedgerState blk ->
  Ap m ExtLedgerState blk ->
  Forker m blk ->
  ResolveBlock m blk ->
  ResolveEndorserBlock m ->
  m (Either (AnnLedgerError ExtLedgerState blk) (ExtLedgerState blk DiffMK, TxsTotals))
applyBlock evs cfg ap fo doResolveBlock doResolveEb = case ap of
  ReapplyVal b ->
    withValues b (return . Right . tickThenReapply evs cfg b)
  ApplyVal b ->
    withValues
      b
      ( \v ->
          case runExcept $ tickThenApply evs cfg b v of
            Left lerr -> pure (Left (AnnLedgerError (castPoint $ getTip v) (blockRealPoint b) lerr))
            Right st -> pure (Right st)
      )
  ReapplyRef r -> do
    b <- doResolveBlock r
    applyBlock evs cfg (ReapplyVal b) fo doResolveBlock doResolveEb
  ApplyRef r -> do
    b <- doResolveBlock r
    applyBlock evs cfg (ApplyVal b) fo doResolveBlock doResolveEb
 where
  withValues ::
    blk ->
    ( ExtLedgerState blk ValuesMK ->
      m (Either (AnnLedgerError ExtLedgerState blk) (ExtLedgerState blk DiffMK))
    ) ->
    m (Either (AnnLedgerError ExtLedgerState blk) (ExtLedgerState blk DiffMK, TxsTotals))
  withValues blk f = do
    l <- atomically $ forkerGetLedgerState fo
    (vs, eb) <- applyEndorserBlockIfCertified cfg doResolveEb (forkerReadTables fo) blk l
    let totals = foldMap snd eb <> blockTxsTotals blk
    fmap (\st -> (maybe id (prependDiffs . fst) eb st, totals)) <$> f vs

-- | Prepare to apply a block on a state.
--
-- A block containing a Leios certificate applies after the endorser block it
-- certifies, which applies on the state its predecessor left. The caller
-- prepends the differences of the endorser block to those of the block. A block
-- that certifies holds no transactions, so it reads no values.
applyEndorserBlockIfCertified ::
  (ApplyBlock ExtLedgerState blk, BlockSupportsLeios blk, MonadThrow m) =>
  LedgerCfg ExtLedgerState blk ->
  ResolveEndorserBlock m ->
  ReadLedgerTables m blk ->
  blk ->
  ExtLedgerState blk EmptyMK ->
  m
    ( -- The resulting ledger state with values loaded for blk.
      ExtLedgerState blk ValuesMK
    , -- The differences of the endorser block and the totals of its
      -- transactions, if blk certifies one.
      Maybe (ExtLedgerState blk DiffMK, TxsTotals)
    )
applyEndorserBlockIfCertified cfg doResolveEb readTables blk st =
  case ledgerAnnouncedLeiosPoint (ledgerState st) <* blockLeiosCert blk of
    Nothing -> do
      values <- readTables keys
      pure (st `withLedgerTables` values, Nothing)
    Just point -> do
      serialised <- doResolveEb point
      -- Like a block's, the endorser block's ledger events are not kept here.
      (ebDiffs, totals) <-
        applyEndorserBlock
          OmitLedgerEvents
          (configLedger (getExtLedgerCfg cfg))
          readTables
          serialised
          (ledgerState st)
          >>= either
            (throwIO . ExnCannotApplyEndorserBlock point)
            (\(res, totals) -> pure (lrResult res, totals))
      let ebSt = st{ledgerState = ebDiffs}
      pure (forgetLedgerTables ebSt `withLedgerTables` emptyLedgerTables, Just (ebSt, totals))
 where
  keys = getBlockKeySets blk

-- | If applying a block on top of the ledger state at the tip is succesful,
-- push the resulting ledger state to the forker, and return it.
applyThenPush ::
  (ApplyBlock ExtLedgerState blk, BlockSupportsLeios blk, MonadSTM m, MonadThrow m) =>
  ComputeLedgerEvents ->
  LedgerCfg ExtLedgerState blk ->
  Ap m ExtLedgerState blk ->
  Forker m blk ->
  ResolveBlock m blk ->
  ResolveEndorserBlock m ->
  m (Either (AnnLedgerError ExtLedgerState blk) (ExtLedgerState blk DiffMK, TxsTotals))
applyThenPush evs cfg ap fo doResolve doResolveEb = do
  eLerr <- applyBlock evs cfg ap fo doResolve doResolveEb
  case eLerr of
    Left err -> pure (Left err)
    Right (st, totals) -> Right (st, totals) <$ forkerPush fo st

-- | Apply and push a sequence of blocks (oldest first), and return their
-- headers, anchored where the forker started.
applyThenPushMany ::
  ( ApplyBlock ExtLedgerState blk
  , MonadSTM m
  , MonadThrow m
  , BlockSupportsLeios blk
  , LedgerSupportsProtocol blk
  , HasHardForkHistory blk
  ) =>
  (Pushing blk -> m ()) ->
  (RealPoint blk -> TxsTotals -> m ()) ->
  ComputeLedgerEvents ->
  LedgerCfg ExtLedgerState blk ->
  [(Header blk, Ap m ExtLedgerState blk)] ->
  Forker m blk ->
  ResolveBlock m blk ->
  ResolveEndorserBlock m ->
  m (Either (AnnLedgerError ExtLedgerState blk) (AnchoredFragment (HeaderWithTime blk)))
applyThenPushMany trace tracePushed evs cfg aps fo doResolveBlock doResolveEb = do
  start <- atomically $ forkerGetLedgerState fo
  pushAndTrace (AF.Empty (anchorOf start)) (chainDepOf start) aps
 where
  lcfg = configLedger (getExtLedgerCfg cfg)

  chainDepOf st = headerStateChainDep (headerState st)

  anchorOf st = case headerStateTip (headerState st) of
    Origin -> AF.AnchorGenesis
    NotOrigin annTip ->
      AF.Anchor (annTipSlotNo annTip) (annTipHash annTip) (annTipBlockNo annTip)

  pushAndTrace acc _predChainDep [] = pure $ Right acc
  pushAndTrace acc predChainDep ((hdr, ap) : aps') = do
    trace $ Pushing . toRealPoint $ ap
    res <- applyThenPush evs cfg ap fo doResolveBlock doResolveEb
    case res of
      Left err -> pure (Left err)
      Right (st, totals) -> do
        tracePushed (toRealPoint ap) totals
        -- The state the block produced can translate the block's slot, which
        -- is that state's tip slot, and gives the ledger view at that slot,
        -- since the view is a property of the slot.
        let !hwt =
              HeaderWithTime
                { hwtHeader = hdr
                , hwtSlotRelativeTime =
                    fst $
                      Qry.runQueryPure
                        (Qry.slotToWallclock (blockSlot hdr))
                        (hardForkSummary lcfg (ledgerState st))
                , hwtCertRbInfo =
                    certRbInfo
                      (configBlock (getExtLedgerCfg cfg))
                      hdr
                      (AF.headSlot acc)
                      (leiosLedgerViewAtTip lcfg (ledgerState st))
                      predChainDep
                }
        pushAndTrace (acc AF.:> hwt) (chainDepOf st) aps'

{-------------------------------------------------------------------------------
  Finding blocks
-------------------------------------------------------------------------------}

-- | Resolve a block
--
-- Resolving a block reference to the actual block lives in @m@ because
-- it might need to read the block from disk (and can therefore not be
-- done inside an STM transaction).
--
-- NOTE: The ledger DB will only ask the 'ChainDB' for blocks it knows
-- must exist. If the 'ChainDB' is unable to fulfill the request, data
-- corruption must have happened and the 'ChainDB' should trigger
-- validation mode.
type ResolveBlock m blk = RealPoint blk -> m blk

-- | Load the endorser block a block certifies, at the point its predecessor
-- announced it.
--
-- Like 'ResolveBlock', the endorser block must exist, or data corruption must have
-- happened.
type ResolveEndorserBlock m = LeiosPoint -> m SerialisedEndorserBlock

-- | An endorser block a block certifies cannot be applied. If it does not
-- decode, data corruption must have happened.
data ExnCannotApplyEndorserBlock = ExnCannotApplyEndorserBlock LeiosPoint ApplyEndorserBlockError
  deriving Show
  deriving anyclass Exception

{-------------------------------------------------------------------------------
  Validation
-------------------------------------------------------------------------------}

-- | A helpful type for a callback of the validation logic
--
-- The latest iteration of the maintenance of backend resources held
-- by 'Forker's relies heavily on 'bracket'. For that reason, we end
-- up passing a "success continuation" through several layers of
-- interface, which runs inside of those brackets.
--
-- This type makes that continuation easier to recognize. In
-- particular, any continuation that ends with @res -> m ()@ is
-- commonly used as "how to close a @res@", which is *NOT* the case
-- here. So it's preferable to use this more perspicious type in
-- signatures.
--
-- Its argument holds the headers of the blocks that validation pushed onto the
-- forker, anchored where the forker started.
newtype SuccessForkerAction m blk = MkSuccessForkerAction
  { applySuccessForkerAction :: AnchoredFragment (HeaderWithTime blk) -> Forker m blk -> m ()
  }

-- | When validating a sequence of blocks, these are the possible outcomes.
data ValidateResult l blk
  = -- | The headers of the validated blocks, as for 'SuccessForkerAction'
    ValidateSuccessful (AnchoredFragment (HeaderWithTime blk))
  | ValidateLedgerError (AnnLedgerError l blk)
  | ValidateExceededRollBack ExceededRollback

{-------------------------------------------------------------------------------
  An annotated ledger error
-------------------------------------------------------------------------------}

-- | Annotated ledger errors
data AnnLedgerError l blk = AnnLedgerError
  { annLedgerBaseRef :: Point blk
  -- ^ The last block that was valid
  , annLedgerErrRef :: RealPoint blk
  -- ^ Reference to the block that had the error
  , annLedgerErr :: LedgerErr l blk
  -- ^ The ledger error itself
  }

type AnnLedgerError' blk = AnnLedgerError ExtLedgerState blk

{-------------------------------------------------------------------------------
  Trace validation events
-------------------------------------------------------------------------------}

newtype PushStart blk = PushStart {unPushStart :: RealPoint blk}
  deriving (Show, Eq)

newtype PushGoal blk = PushGoal {unPushGoal :: RealPoint blk}
  deriving (Show, Eq)

newtype Pushing blk = Pushing {unPushing :: RealPoint blk}
  deriving (Show, Eq)

data TraceValidateEvent blk
  = -- | Event fired when we are about to push a block to a forker
    StartedPushingBlockToTheLedgerDb
      -- | Point from which we started pushing new blocks
      !(PushStart blk)
      -- | Point to which we are updating the ledger, the last event
      -- StartedPushingBlockToTheLedgerDb will have Pushing and PushGoal
      -- wrapping over the same RealPoint
      (PushGoal blk)
      -- | Point which block we are about to push
      !(Pushing blk)
  | -- | The ledger applied a block, with the totals of the transactions applied
    -- through it: its own and those of the endorser block it certifies. Lazy
    -- in the totals, which only the trace needs.
    AppliedBlockTotals !(RealPoint blk) TxsTotals
  deriving (Show, Eq, Generic)

{-------------------------------------------------------------------------------
  Forker events
-------------------------------------------------------------------------------}

data TraceForkerEventWithKey
  = TraceForkerEventWithKey ForkerKey TraceForkerEvent
  deriving (Show, Eq)

data TraceForkerEvent
  = ForkerOpen
  | ForkerReadTables EnclosingTimed
  | ForkerRangeReadTables EnclosingTimed
  | ForkerReadStatistics
  | ForkerPush EnclosingTimed
  | ForkerClose ForkerWasCommitted
  deriving (Show, Eq)

data ForkerWasCommitted
  = ForkerWasCommitted
  | ForkerWasUncommitted
  deriving (Eq, Show)
