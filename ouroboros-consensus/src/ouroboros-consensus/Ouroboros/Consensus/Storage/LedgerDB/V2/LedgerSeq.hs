{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The data structure that holds the cached ledger states.
module Ouroboros.Consensus.Storage.LedgerDB.V2.LedgerSeq
  ( -- * LedgerHandles
    LedgerTablesHandle (..)

    -- * The ledger seq
  , LedgerSeq (..)
  , StateRef (..)
  , closeLedgerSeq
  , empty
  , empty'

    -- * Apply Blocks
  , extend
  , prune
  , pruneToImmTipOnly
  , reapplyBlock
  , reapplyThenPush

    -- * Queries
  , anchor
  , anchorHandle
  , current
  , currentHandle
  , getPastLedgerAt
  , immutableTipSlot
  , isSaturated
  , maxRollback
  , rollback
  , rollbackN
  , rollbackToAnchor
  , rollbackToPoint
  , snapshots
  , tip
  , volatileStatesBimap
  ) where

import Cardano.Ledger.BaseTypes
import Data.Function (on)
import Data.Word
import GHC.Generics
import NoThunks.Class
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Config.SecurityParam
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsProtocol
import Ouroboros.Consensus.Ledger.Tables.Utils
import Ouroboros.Consensus.Peras.Context
import Ouroboros.Consensus.Storage.LedgerDB.API
import Ouroboros.Consensus.Storage.LedgerDB.Forker
  ( ResolveEndorserBlock
  , applyEndorserBlockIfCertified
  )
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.AnchoredSeq hiding
  ( anchor
  , last
  , map
  , rollback
  )
import qualified Ouroboros.Network.AnchoredSeq as AS hiding (map)
import System.FS.CRC (CRC)
import Prelude hiding (read)

{-------------------------------------------------------------------------------
  LedgerTablesHandles
-------------------------------------------------------------------------------}

-- | The interface fulfilled by handles on both the InMemory and LSM handles.
--
-- The most relevant concept is handle duplication:
--
-- A duplicated handle must provide access to all the data that was there in
-- the original handle while being able to mutate in ways different than the
-- original handle.
--
-- When applying diffs to a table, we will first duplicate the handle, then
-- apply the diffs in the copy. It is expected that duplicating the handle
-- takes constant time.
data LedgerTablesHandle m blk = LedgerTablesHandle
  { close :: !(m ())
  -- ^ Close the handle
  , duplicateWithDiffs ::
      !(ExtLedgerState blk EmptyMK -> ExtLedgerState blk DiffMK -> m (LedgerTablesHandle m blk))
  -- ^ Create a new handle by duplicating this one and push some diffs to it.
  --
  -- The first argument has to be the ledger state before applying
  -- the block, the second argument should be the ledger state after
  -- applying a block. See 'CanUpgradeLedgerTables'.
  --
  -- Note 'CanUpgradeLedgerTables' is only used in the InMemory backend.
  --
  -- This is expected to be used when applying new blocks onto a forker, which
  -- happens only in chain selection (see 'forkerPush') and initial chain
  -- selection (see 'reapplyBlock').
  , duplicate :: !(m (LedgerTablesHandle m blk))
  -- ^ Create an duplicate of a handle. This will be used when opening read-only
  -- forkers and also to open the first handle for a forker used in chain
  -- selection.
  , read :: !(ExtLedgerState blk EmptyMK -> LedgerTables blk KeysMK -> m (LedgerTables blk ValuesMK))
  -- ^ Read values for the given keys from the tables, and deserialize them as
  -- if they were from the same era as the given ledger state.
  , readRange ::
      !( ExtLedgerState blk EmptyMK ->
         (Maybe (TxIn blk), Int) ->
         m (LedgerTables blk ValuesMK, Maybe (TxIn blk))
       )
  -- ^ Read the requested number of values, possibly starting from the given
  -- key, from the tables, and deserialize them as if they were from the same
  -- era as the given ledger state.
  --
  -- The returned value contains both the read values as well as the last key
  -- retrieved. This is necessary in case the backend uses a serialization
  -- format such that the order in the store (which will be used when reading)
  -- might not match the order in a Haskell @Map@ (induced by @Ord@), so the
  -- backend must tell which key it read last (if any).
  --
  -- The last key retrieved is part of the map too. It is intended to be fed
  -- back into the next iteration of the range read. If the function returns
  -- Nothing, it means the read returned no results, or in other words, we
  -- reached the end of the ledger tables.
  , readAll :: !(ExtLedgerState blk EmptyMK -> m (LedgerTables blk ValuesMK))
  -- ^ Costly read all operation, not to be used in Consensus but only in
  -- snapshot-converter executable. The values will be read as if they were from
  -- the same era as the given ledger state.
  , takeHandleSnapshot :: !(ExtLedgerState blk EmptyMK -> String -> m (Maybe CRC))
  -- ^ Take a snapshot of a handle. The given ledger state is used to decide the
  -- encoding of the values based on the current era.
  --
  -- It returns a CRC only on backends that support it, as the InMemory backend.
  , tablesSize :: !Int
  -- ^ Consult the size of the ledger tables in the database.
  }
  deriving NoThunks via OnlyCheckWhnfNamed "LedgerTablesHandle" (LedgerTablesHandle m blk)

{-------------------------------------------------------------------------------
  StateRef, represents a full ledger state, i.e. with a handle for its tables
-------------------------------------------------------------------------------}

-- | For single era blocks, it would be the same to hold a stowed ledger state
-- (@'LedgerTables' ('LedgerState' blk) 'EmptyMK'@), an unstowed one
-- (@'LedgerTables' ('LedgerState' blk) 'ValuesMK'@) or a tuple with the state
-- and the tables ('LedgerState' blk 'EmptyMK', 'LedgerTables' ('LedgerState'
-- blk) 'ValuesMK'), however, for a hard fork block, these are not equivalent.
--
-- If we were to hold a sequence of type @LedgerState blk EmptyMK@ with stowed
-- values, we would have to translate the entirety of the tables on epoch
-- boundaries.
--
-- If we were to hold a sequence of type @LedgerState blk ValuesMK@ we would
-- have the same problem as the @mk@ in the state actually refers to the @mk@ in
-- the @HardForkState@'ed state.
--
-- Therefore it sounds reasonable to hold a @LedgerState blk EmptyMK@ with no
-- values, and a @LedgerTables blk ValuesMK@ next to it, that will live its
-- entire lifetime as @LedgerTables@ of the @HardForkBlock@.
data StateRef m blk = StateRef
  { state :: !(ExtLedgerState blk EmptyMK)
  , tables :: !(LedgerTablesHandle m blk)
  }
  deriving Generic

deriving instance
  (IOLike m, NoThunks (PerasVotingCommittee blk), LedgerSupportsProtocol blk) =>
  NoThunks (StateRef m blk)

instance (Eq (PerasVotingCommittee blk), LedgerSupportsProtocol blk) => Eq (StateRef m blk) where
  (==) = (==) `on` state

instance (Show (PerasVotingCommittee blk), LedgerSupportsProtocol blk) => Show (StateRef m blk) where
  show = show . state

instance IsLedger LedgerState blk => Anchorable (WithOrigin SlotNo) (StateRef m blk) (StateRef m blk) where
  asAnchor = id
  getAnchorMeasure _ = getTipSlot . state

{-------------------------------------------------------------------------------
  The LedgerSeq
-------------------------------------------------------------------------------}

newtype LedgerSeq m blk = LedgerSeq
  { getLedgerSeq ::
      AnchoredSeq (WithOrigin SlotNo) (StateRef m blk) (StateRef m blk)
  }
  deriving Generic

deriving newtype instance
  ( IOLike m
  , NoThunks (PerasVotingCommittee blk)
  , LedgerSupportsProtocol blk
  ) =>
  NoThunks (LedgerSeq m blk)

deriving newtype instance
  (Eq (PerasVotingCommittee blk), LedgerSupportsProtocol blk) => Eq (LedgerSeq m blk)
deriving newtype instance
  (Show (PerasVotingCommittee blk), LedgerSupportsProtocol blk) => Show (LedgerSeq m blk)

{-------------------------------------------------------------------------------
  Construction
-------------------------------------------------------------------------------}

-- | Creates an empty @LedgerSeq@
empty ::
  (IsLedger LedgerState blk, IOLike m) =>
  ExtLedgerState blk EmptyMK ->
  init ->
  (init -> m (LedgerTablesHandle m blk)) ->
  m (LedgerSeq m blk)
empty st tbs new = LedgerSeq . AS.Empty . StateRef st <$> new tbs

-- | Creates an empty @LedgerSeq@
empty' ::
  ( IsLedger LedgerState blk
  , IOLike m
  , HasLedgerTables LedgerState blk
  ) =>
  ExtLedgerState blk ValuesMK ->
  (ExtLedgerState blk ValuesMK -> m (LedgerTablesHandle m blk)) ->
  m (LedgerSeq m blk)
empty' st = empty (forgetLedgerTables st) st

-- | Close all 'LedgerTablesHandle' in this 'LedgerSeq', in particular that on
-- the anchor.
closeLedgerSeq :: Monad m => LedgerSeq m blk -> m ()
closeLedgerSeq (LedgerSeq l) =
  mapM_ (close . tables) $ AS.anchor l : AS.toOldestFirst l

{-------------------------------------------------------------------------------
  Apply blocks
-------------------------------------------------------------------------------}

-- | Apply a block on top of the ledger state and extend the LedgerSeq with
-- the result ledger state.
--
-- The @fst@ component of the result should be run to close the pruned states.
reapplyThenPush ::
  ( IOLike m
  , BlockSupportsPeras blk
  , StateSupportsPerasEpochContext blk
  , BlockSupportsLeios blk
  , LedgerSupportsProtocol blk
  ) =>
  ResolveEndorserBlock m ->
  LedgerDbCfg blk ->
  blk ->
  LedgerSeq m blk ->
  m (LedgerSeq m blk)
reapplyThenPush doResolveEb cfg ap db = do
  newSt <- reapplyBlock (ledgerDbCfgComputeLedgerEvents cfg) (ledgerDbCfg cfg) doResolveEb ap db
  let (m, db') = pruneToImmTipOnly $ extend newSt db
  m
  pure db'

reapplyBlock ::
  ( IOLike m
  , BlockSupportsPeras blk
  , StateSupportsPerasEpochContext blk
  , BlockSupportsLeios blk
  , LedgerSupportsProtocol blk
  ) =>
  ComputeLedgerEvents ->
  LedgerCfg ExtLedgerState blk ->
  ResolveEndorserBlock m ->
  blk ->
  LedgerSeq m blk ->
  m (StateRef m blk)
reapplyBlock evs cfg doResolveEb b db = do
  let StateRef st tbs = currentHandle db
  (vals, ebDiffs) <- applyEndorserBlockIfCertified cfg doResolveEb (read tbs st) b st
  let st' = maybe id (prependDiffs . fst) ebDiffs $ tickThenReapply evs cfg b vals
      newst = forgetLedgerTables st'

  newtbs <- duplicateWithDiffs tbs st st'
  pure (StateRef newst newtbs)

-- | Prune older ledger states according to the given 'LedgerDbPrune' strategy.
--
-- The @fst@ component of the returned value is an action closing the pruned
-- ledger states.
--
-- >>> ldb  = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> ldb' = LedgerSeq $ AS.fromOldestFirst     l1 [l2, l3]
-- >>> snd (prune (LedgerDbPruneBeforeSlot 1) ldb) == ldb'
-- True
--
-- where @lX@ is a ledger state from slot @X-1@ (or 'Origin' for @l0@).
prune ::
  (IsLedger LedgerState blk, Monad m) =>
  LedgerDbPrune ->
  LedgerSeq m blk ->
  (m (), LedgerSeq m blk)
prune howToPrune (LedgerSeq ldb) = case howToPrune of
  LedgerDbPruneAll ->
    (closeButHead before, LedgerSeq after)
   where
    (before, after) = (ldb, AS.Empty (AS.headAnchor ldb))
  LedgerDbPruneBeforeSlot slot ->
    (closeButHead before, LedgerSeq after)
   where
    -- The anchor of @vol'@ might still have a tip slot older than @slot@, which
    -- is fine to ignore (we will prune it later).
    (before, after) = AS.splitAtMeasure (NotOrigin slot) ldb
 where
  -- Above, we split @ldb@ into two sequences @before@ and @after@ such that
  -- @AS.headAnchor before == AS.anchor after@. We want to close all handles of
  -- @ldb@ not present in @after@, which are none if @before@ is empty, and all
  -- (in particular the anchor) of @before@ apart from the the head of @before@
  -- if @before@ is non-empty.
  closeButHead = \case
    AS.Empty _ -> pure ()
    toPrune AS.:> _ -> closeLedgerSeq (LedgerSeq toPrune)

-- NOTE: we must inline 'prune' otherwise we get unexplained thunks in
-- 'LedgerSeq' and thus a space leak. Alternatively, we could disable the
-- @-fstrictness@ optimisation (enabled by default for -O1). See
-- https://github.com/IntersectMBO/ouroboros-network/issues/2532.
--
-- NOTE (@js): this INLINE was inherited from before UTxO-HD, so maybe it is not
-- needed anymore.
{-# INLINE prune #-}

-- | Extending the LedgerDB with a valid ledger state.
--
-- >>> ldb            = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> LedgerSeq ldb' = extend l4 ldb
-- >>> AS.toOldestFirst ldb' == [l1, l2, l3, l4]
-- True
extend ::
  IsLedger LedgerState blk =>
  StateRef m blk ->
  LedgerSeq m blk ->
  LedgerSeq m blk
extend newState =
  LedgerSeq . (:> newState) . getLedgerSeq

{-------------------------------------------------------------------------------
  Reset
-------------------------------------------------------------------------------}

-- | Set the volatile tip as the immutable tip and prune all older states.
--
-- >>> ldb  = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> LedgerSeq ldb' = snd $ pruneToImmTipOnly ldb
-- >>> AS.anchor ldb' == l3 && AS.toOldestFirst ldb' == []
-- True
pruneToImmTipOnly ::
  (IsLedger LedgerState blk, Monad m) =>
  LedgerSeq m blk ->
  (m (), LedgerSeq m blk)
pruneToImmTipOnly = prune LedgerDbPruneAll

{-------------------------------------------------------------------------------
  Internal: rolling back
-------------------------------------------------------------------------------}

-- | Rollback @n@ ledger states.
--
-- Returns 'Nothing' if maximum rollback (usually @k@, but can be less on
-- startup or under corruption) is exceeded.
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> fmap (([l1] ==) . AS.toOldestFirst . getLedgerSeq) (rollbackN 2 ldb)
-- Just True
rollbackN ::
  IsLedger LedgerState blk =>
  Word64 ->
  LedgerSeq m blk ->
  Maybe (LedgerSeq m blk)
rollbackN n ldb
  | n <= maxRollback ldb =
      Just $ LedgerSeq (AS.dropNewest (fromIntegral n) $ getLedgerSeq ldb)
  | otherwise =
      Nothing

{-------------------------------------------------------------------------------
  Queries
-------------------------------------------------------------------------------}

-- | The ledger state at the tip of the chain
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> l3s == current ldb
-- True
current :: IsLedger LedgerState blk => LedgerSeq m blk -> ExtLedgerState blk EmptyMK
current = state . currentHandle

currentHandle :: IsLedger LedgerState blk => LedgerSeq m blk -> StateRef m blk
currentHandle = headAnchor . getLedgerSeq

-- | The ledger state at the anchor of the Volatile chain (i.e. the immutable
-- tip).
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> l0s == anchor ldb
-- True
anchor :: LedgerSeq m blk -> ExtLedgerState blk EmptyMK
anchor = state . anchorHandle

anchorHandle :: LedgerSeq m blk -> StateRef m blk
anchorHandle = AS.anchor . getLedgerSeq

-- | All snapshots currently stored by the ledger DB (new to old)
--
-- This also includes the snapshot at the anchor. For each snapshot we also
-- return the distance from the tip.
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> [(0, l3s), (1, l2s), (2, l1s)] == snapshots ldb
-- True
snapshots :: LedgerSeq m blk -> [(Word64, ExtLedgerState blk EmptyMK)]
snapshots =
  zip [0 ..]
    . map state
    . AS.toNewestFirst
    . getLedgerSeq

-- | How many blocks can we currently roll back?
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> maxRollback ldb
-- 3
maxRollback :: IsLedger LedgerState blk => LedgerSeq m blk -> Word64
maxRollback =
  fromIntegral
    . AS.length
    . getLedgerSeq

-- | Reference to the block at the tip of the chain
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> tip ldb == getTip l3s
-- True
tip :: IsLedger LedgerState blk => LedgerSeq m blk -> Point (ExtLedgerState blk)
tip = castPoint . getTip . current

-- | Have we seen at least @k@ blocks?
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> isSaturated (SecurityParam (unsafeNonZero 3)) ldb
-- True
-- >>> isSaturated (SecurityParam (unsafeNonZero 4)) ldb
-- False
isSaturated :: IsLedger LedgerState blk => SecurityParam -> LedgerSeq m blk -> Bool
isSaturated (SecurityParam k) db =
  maxRollback db >= unNonZero k

-- | Get a past ledger state
--
--  \( O(\log(\min(i,n-i)) \)
--
-- When no ledger state (or anchor) has the given 'Point', 'Nothing' is
-- returned.
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> getPastLedgerAt (Point (At (Block 4 4)) :: Point B) ldb == Nothing
-- True
-- >>> getPastLedgerAt (Point (At (Block 1 1)) :: Point B) ldb == Just l2s
-- True
getPastLedgerAt ::
  (IsLedger LedgerState blk, HasHeader blk) =>
  Point blk ->
  LedgerSeq m blk ->
  Maybe (ExtLedgerState blk EmptyMK)
getPastLedgerAt pt db = current <$> rollback pt db

-- | Roll back the volatile states up to the specified point.
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> Just (LedgerSeq ldb') = rollbackToPoint (Point Origin) ldb
-- >>> AS.anchor ldb' == l0 && AS.toOldestFirst ldb' == []
-- True
-- >>> rollbackToPoint (Point (At (Block 1 2))) ldb == Nothing
-- True
-- >>> Just (LedgerSeq ldb') = rollbackToPoint (Point (At (Block 1 1))) ldb
-- >>> AS.anchor ldb' == l0 && AS.toOldestFirst ldb' == [l1, l2]
-- True
rollbackToPoint ::
  (StandardHash blk, IsLedger LedgerState blk) =>
  Point (ExtLedgerState blk) -> LedgerSeq m blk -> Maybe (LedgerSeq m blk)
rollbackToPoint pt (LedgerSeq ldb) = do
  LedgerSeq
    <$> AS.rollback
      (pointSlot pt)
      ((== pt) . getTip . either state state)
      ldb

-- | Rollback the volatile states up to the volatile anchor.
--
-- >>> ldb = LedgerSeq $ AS.fromOldestFirst l0 [l1, l2, l3]
-- >>> LedgerSeq ldb' = rollbackToAnchor ldb
-- >>> AS.anchor ldb' == l0 && AS.toOldestFirst ldb' == []
-- True
rollbackToAnchor ::
  IsLedger LedgerState blk => LedgerSeq m blk -> LedgerSeq m blk
rollbackToAnchor (LedgerSeq vol) =
  LedgerSeq (AS.Empty (AS.anchor vol))

-- | Get a prefix of the LedgerDB that ends at the given point
--
--  \( O(\log(\min(i,n-i)) \)
--
-- When no ledger state (or anchor) has the given 'Point', 'Nothing' is
-- returned.
rollback ::
  (IsLedger LedgerState blk, HasHeader blk) =>
  Point blk ->
  LedgerSeq m blk ->
  Maybe (LedgerSeq m blk)
rollback pt db
  | pt == castPoint (getTip (anchor db)) =
      Just $ rollbackToAnchor db
  | otherwise =
      rollbackToPoint (castPoint pt) db

immutableTipSlot ::
  IsLedger LedgerState blk => LedgerSeq m blk -> WithOrigin SlotNo
immutableTipSlot =
  getTipSlot
    . state
    . AS.anchor
    . getLedgerSeq

-- | Transform the underlying volatile 'AnchoredSeq' using the given functions.
volatileStatesBimap ::
  AS.Anchorable (WithOrigin SlotNo) a b =>
  (ExtLedgerState blk EmptyMK -> a) ->
  (ExtLedgerState blk EmptyMK -> b) ->
  LedgerSeq m blk ->
  AS.AnchoredSeq (WithOrigin SlotNo) a b
volatileStatesBimap f g =
  AS.bimap (f . state) (g . state)
    . getLedgerSeq

{-------------------------------------------------------------------------------
  docspec setup
-------------------------------------------------------------------------------}

-- $setup
-- >>> :set -XTypeFamilies -XUndecidableInstances -XFlexibleInstances -XFlexibleContexts -XTypeApplications -XMultiParamTypeClasses
-- >>> import qualified Ouroboros.Network.AnchoredSeq as AS
-- >>> import Ouroboros.Network.Block
-- >>> import Ouroboros.Network.Point
-- >>> import Ouroboros.Consensus.Block (BlockProtocol)
-- >>> import Ouroboros.Consensus.HeaderValidation (genesisHeaderState)
-- >>> import Ouroboros.Consensus.Ledger.Extended
-- >>> import Ouroboros.Consensus.Ledger.Peras (PerasState (..))
-- >>> import Ouroboros.Consensus.Ledger.Tables
-- >>> import Ouroboros.Consensus.Ledger.Tables.Utils
-- >>> import Ouroboros.Consensus.Ledger.Basics
-- >>> import Ouroboros.Consensus.Config
-- >>> import Ouroboros.Consensus.Peras.Context (PerasEpochContextResolver (..))
-- >>> import Ouroboros.Consensus.Protocol.BFT (Bft)
-- >>> import Ouroboros.Consensus.Ticked (Ticked)
-- >>> import Ouroboros.Consensus.Storage.LedgerDB.V2.InMemory
-- >>> import Ouroboros.Consensus.Util.IndexedMemPack
-- >>> import Ouroboros.Consensus.Storage.LedgerDB.API
-- >>> import Cardano.Ledger.BaseTypes.NonZero
-- >>> import Data.Function (on)
-- >>> import Data.Maybe.Strict (StrictMaybe (..))
-- >>> import Data.Void
-- >>> import Cardano.Slotting.Slot
-- >>> import Data.Proxy
-- >>> import NoThunks.Class (NoThunks (..))
--
-- >>> data B
-- >>> type instance HeaderHash B = Int
-- >>> instance StandardHash B
-- >>> instance HasHeader B where getHeaderFields = undefined
-- >>> type instance BlockProtocol B = Bft Void
--
-- >>> type instance TxIn B = Void
-- >>> type instance TxOut B = Void
--
-- >>> data instance LedgerState B (mk :: MapKind) = LS (Point B) deriving (Eq, Show)
-- >>> data instance Ticked LedgerState B (mk :: MapKind) = TLS (Point B)
-- >>> type instance LedgerCfg LedgerState B = ()
-- >>> :{
--  instance NoThunks (LedgerState B mk) where
--    wNoThunks _ _ = pure Nothing
--    showTypeOf _ = "LedgerState B"
--  instance GetTip (LedgerState B) where
--    getTip (LS p) = castPoint p
--  instance GetTip (Ticked LedgerState B) where
--    getTip (TLS p) = castPoint p
--  instance IsLedger LedgerState B where
--    type LedgerErr LedgerState B = ()
--    applyChainTickLedgerResult = undefined
-- :}
--
-- Ledger states (and therefore 'StateRef's and 'LedgerSeq's) are compared by
-- their 'ledgerState' only, as @B@ does not satisfy 'LedgerSupportsProtocol'.
--
-- >>> :{
--  instance {-# OVERLAPPING #-} Eq (ExtLedgerState B mk) where
--    (==) = (==) `on` ledgerState
--  instance {-# OVERLAPPING #-} Eq (StateRef m B) where
--    (==) = (==) `on` state
--  instance {-# OVERLAPPING #-} Eq (LedgerSeq m B) where
--    (==) = (==) `on` getLedgerSeq
-- :}
--
-- >>> :{
--  ext p =
--    ExtLedgerState
--      (LS p)
--      (genesisHeaderState ())
--      (PerasState (PerasEpochContextResolverError "") SNothing)
--  s :: [ExtLedgerState B EmptyMK]
--  s = [ ext (Point Origin)
--      , ext (Point (At (Block 0 0)))
--      , ext (Point (At (Block 1 1)))
--      , ext (Point (At (Block 2 2)))
--      , ext (Point (At (Block 3 3)))
--      ]
-- :}
--
-- >>> [l0s, l1s, l2s, l3s, l4s] = s
--
-- >>> :{
--  instance LedgerTablesAreTrivial LedgerState B where
--    convertMapKind (LS p) = LS p
--  instance HasLedgerTables LedgerState B where
--    projectLedgerTables _ = trivialLedgerTables (Proxy @LedgerState)
--    withLedgerTables st _ = convertMapKind st
--  instance IndexedMemPack LedgerState B Void where
--    indexedTypeName _ _ = typeName @Void
--    indexedPackedByteCount _ = packedByteCount
--    indexedPackM _ = packM
--    indexedUnpackM _ = unpackM
-- :}
--
-- >>> :{
--  emptyHandle =
--     LedgerTablesHandle
--        (pure ())
--        (\_ _ -> pure emptyHandle)
--        (pure emptyHandle)
--        (\_ _ -> pure (trivialLedgerTables (Proxy @LedgerState)))
--        (\_ _ -> pure (trivialLedgerTables (Proxy @LedgerState), Nothing))
--        (\_ -> pure (trivialLedgerTables (Proxy @LedgerState)))
--        (\_ _ -> undefined)
--        0 :: LedgerTablesHandle IO B
-- :}
--
-- >>> [l0, l1, l2, l3, l4] = map (flip StateRef emptyHandle) s
