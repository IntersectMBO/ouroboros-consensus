{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Ouroboros.Consensus.Block.Forging
  ( BlockForging (..)
  , MkBlockForging (..)
  , CannotForge
  , ForgeStateInfo
  , ForgeStateUpdateError
  , ForgeStateUpdateInfo (..)
  , ShouldForge (..)
  , castForgeStateUpdateInfo
  , checkShouldForge
  , checkShouldForgeWith
  , forgeStateUpdateInfoFromUpdateInfo

    -- * 'UpdateInfo'
  , UpdateInfo (..)

    -- * 'ForgeBlockArgs'
  , ForgeBlockArgs (..)

    -- * 'ForgeBlockResult'
  , ForgeBlockResult (..)
  ) where

import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Ledger.BaseTypes (UnitInterval)
import Control.Tracer (Tracer, traceWith)
import Data.Kind (Type)
import Data.Text (Text)
import GHC.Stack
import Ouroboros.Consensus.Block.Abstract
import Ouroboros.Consensus.Block.SupportsPeras (PerasCert)
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Leios.Types (ForgedEndorserBlock)
import Ouroboros.Consensus.Protocol.Abstract
import Ouroboros.Consensus.Ticked

-- | Information about why we /cannot/ forge a block, although we are a leader
--
-- This should happen only rarely. An example might be that our hot key
-- does not (yet/anymore) match the delegation state.
type family CannotForge blk :: Type

-- | Returned when a call to 'updateForgeState' succeeded and caused the forge
-- state to change. This info is traced.
type family ForgeStateInfo blk :: Type

-- | Returned when a call 'updateForgeState' failed, e.g., because the KES key
-- is no longer valid. This info is traced.
type family ForgeStateUpdateError blk :: Type

-- | The result of 'updateForgeState'.
--
-- Note: the forge state itself is implicit and not reflected in the types.
data ForgeStateUpdateInfo blk
  = -- | NB The update might have not changed the forge state.
    ForgeStateUpdated (ForgeStateInfo blk)
  | ForgeStateUpdateFailed (ForgeStateUpdateError blk)
  | -- | A node was prevented from forging for an artificial reason, such as
    -- testing, benchmarking, etc. It's /artificial/ in that this constructor
    -- should never occur in a production deployment.
    ForgeStateUpdateSuppressed

deriving instance
  (Show (ForgeStateInfo blk), Show (ForgeStateUpdateError blk)) =>
  Show (ForgeStateUpdateInfo blk)

castForgeStateUpdateInfo ::
  ( ForgeStateInfo blk ~ ForgeStateInfo blk'
  , ForgeStateUpdateError blk ~ ForgeStateUpdateError blk'
  ) =>
  ForgeStateUpdateInfo blk -> ForgeStateUpdateInfo blk'
castForgeStateUpdateInfo = \case
  ForgeStateUpdated x -> ForgeStateUpdated x
  ForgeStateUpdateFailed x -> ForgeStateUpdateFailed x
  ForgeStateUpdateSuppressed -> ForgeStateUpdateSuppressed

-- | Stateful wrapper around block production
--
-- NOTE: do not refer to the consensus or ledger config in the closure of this
-- record because they might contain an @EpochInfo Identity@, which will be
-- incorrect when used as part of the hard fork combinator.
data BlockForging m blk = BlockForging
  { forgeLabel :: Text
  -- ^ Identifier used in the trace messages produced for this
  -- 'BlockForging' record.
  --
  -- Useful when the node is running with multiple sets of credentials.
  , forgeEbCapacityScale :: UnitInterval
  -- ^ Local multiplier for every endorser-block capacity dimension. Use
  -- @maxBound@ for the full protocol limits.
  , canBeLeader :: CanBeLeader (BlockProtocol blk)
  -- ^ Proof that the node can be a leader
  --
  -- NOTE: the other fields of this record may refer to this value (or a
  -- value derived from it) in their closure, which means one should not
  -- override this field independently from the others.
  , updateForgeState ::
      TopLevelConfig blk ->
      SlotNo ->
      Ticked (ChainDepState (BlockProtocol blk)) ->
      m (ForgeStateUpdateInfo blk)
  -- ^ Update the forge state.
  --
  -- When the node can be a leader, this will be called at the start of
  -- each slot, right before calling 'checkCanForge'.
  --
  -- When 'Updated' is returned, we trace the 'ForgeStateInfo'.
  --
  -- When 'UpdateFailed' is returned, we trace the 'ForgeStateUpdateError'
  -- and don't call 'checkCanForge'.
  , checkCanForge ::
      TopLevelConfig blk ->
      SlotNo ->
      Ticked (ChainDepState (BlockProtocol blk)) ->
      IsLeader (BlockProtocol blk) ->
      ForgeStateInfo blk -> -- Proof that 'updateForgeState' did not fail
      Either (CannotForge blk) ()
  -- ^ After checking that the node indeed is a leader ('checkIsLeader'
  -- returned 'Just') and successfully updating the forge state
  -- ('updateForgeState' did not return 'UpdateFailed'), do another check
  -- to see whether we can actually forge a block.
  --
  -- When 'CannotForge' is returned, we don't call 'forgeBlock'.
  , forgeBlock :: ForgeBlockArgs blk -> m (ForgeBlockResult blk)
  -- ^ Forge a block. If the block announces an endorser block, also return
  -- this endorser block.
  , finalize :: m ()
  -- ^ Clean up any unmanaged resources.
  --
  -- Such resources may include KES keys that require explicit erasing
  -- ("secure forgetting"), and threads that connect to a KES agent.
  -- This method will be run once when the block forging thread
  -- terminates, whether cleanly or due to an exception.
  }

-- | 'MkBlockForging' is a wrapper around a monadic action that allocates a
-- 'BlockForging', potentially allocating other linked resources like KES
-- HotKeys, that *MUST* be finalized when the 'BlockForging' is no longer in
-- use. Users of this code must call the 'finalize' function on the returned 'BlockForging' at least once after terminating otherwise allocated resources
-- may leak.
newtype MkBlockForging m blk
  = MkBlockForging {mkBlockForging :: m (BlockForging m blk)}

data ShouldForge blk
  = -- | Before check whether we are a leader in this slot, we tried to update
    --  our forge state ('updateForgeState'), but it failed. We will not check
    --  whether we are leader and will thus not forge a block either.
    --
    -- E.g., we could not evolve our KES key.
    ForgeStateUpdateError (ForgeStateUpdateError blk)
  | -- | We are a leader in this slot, but we cannot forge for a certain
    -- reason.
    --
    -- E.g., our KES key is not yet valid in this slot or we are not the
    -- current delegate of the genesis key we have a delegation certificate
    -- from.
    CannotForge (CannotForge blk)
  | -- | We are not a leader in this slot
    NotLeader
  | -- | We are a leader in this slot and we should forge a block.
    ShouldForge (IsLeader (BlockProtocol blk))

checkShouldForge ::
  forall m blk.
  ( Monad m
  , ConsensusProtocol (BlockProtocol blk)
  , HasCallStack
  ) =>
  BlockForging m blk ->
  Tracer m (ForgeStateInfo blk) ->
  TopLevelConfig blk ->
  SlotNo ->
  Ticked (ChainDepState (BlockProtocol blk)) ->
  m (ShouldForge blk)
checkShouldForge forging forgeStateInfoTracer cfg slot tickedChainDepState =
  checkShouldForgeWith
    -- WARNING: It is critical that we do not depend on the 'BlockForging'
    -- record for the implementation of 'checkIsLeader'. Doing so would
    -- make composing multiple 'BlockForging' values responsible for also
    -- composing the 'checkIsLeader' checks, but that should be the
    -- responsibility of the 'ConsensusProtocol' instance for the
    -- composition of those blocks.
    (checkIsLeader (configConsensus cfg) (canBeLeader forging) slot tickedChainDepState)
    forging
    forgeStateInfoTracer
    cfg
    slot
    tickedChainDepState

-- | 'checkShouldForge' with whether the node leads the slot already known, as
-- 'checkIsLeader' gave it before: when looking ahead for a slot to forge in,
-- say.
checkShouldForgeWith ::
  forall m blk.
  Monad m =>
  Maybe (IsLeader (BlockProtocol blk)) ->
  BlockForging m blk ->
  Tracer m (ForgeStateInfo blk) ->
  TopLevelConfig blk ->
  SlotNo ->
  Ticked (ChainDepState (BlockProtocol blk)) ->
  m (ShouldForge blk)
checkShouldForgeWith
  mbIsLeader
  BlockForging{..}
  forgeStateInfoTracer
  cfg
  slot
  tickedChainDepState =
    updateForgeState cfg slot tickedChainDepState >>= \updateInfo ->
      case updateInfo of
        ForgeStateUpdated info -> handleUpdated info
        ForgeStateUpdateFailed err -> return $ ForgeStateUpdateError err
        ForgeStateUpdateSuppressed -> return NotLeader
   where
    handleUpdated :: ForgeStateInfo blk -> m (ShouldForge blk)
    handleUpdated info = do
      traceWith forgeStateInfoTracer info
      return $ case mbIsLeader of
        Nothing -> NotLeader
        Just isLeader ->
          case checkCanForge cfg slot tickedChainDepState isLeader info of
            Left cannotForge -> CannotForge cannotForge
            Right () -> ShouldForge isLeader

{-------------------------------------------------------------------------------
  UpdateInfo
-------------------------------------------------------------------------------}

-- | The result of updating something, e.g., the forge state.
data UpdateInfo updated failed
  = -- | NOTE: The update may have induced no change.
    Updated updated
  | UpdateFailed failed
  deriving Show

-- | Embed 'UpdateInfo' into 'ForgeStateUpdateInfo'
forgeStateUpdateInfoFromUpdateInfo ::
  UpdateInfo (ForgeStateInfo blk) (ForgeStateUpdateError blk) ->
  ForgeStateUpdateInfo blk
forgeStateUpdateInfoFromUpdateInfo = \case
  Updated info -> ForgeStateUpdated info
  UpdateFailed err -> ForgeStateUpdateFailed err

{-------------------------------------------------------------------------------
  ForgeBlockArgs
-------------------------------------------------------------------------------}

-- | Arguments to 'forgeBlock' aggregated into a single record.
data ForgeBlockArgs blk = ForgeBlockArgs
  { fbConfig :: !(TopLevelConfig blk)
  -- ^ The node's top-level config.
  , fbCurrentBlockNo :: !BlockNo
  -- ^ The block number of the block to be forged.
  , fbCurrentSlotNo :: !SlotNo
  -- ^ The slot number of the block to be forged.
  , fbPerasCert :: !(Maybe (PerasCert blk))
  -- ^ Optional Peras certificate to include in the forged block
  --
  -- For 'blk' that supports Peras 'Nothing' means no certificate.
  -- For 'blk' that doesn't support Peras it's always 'Nothing'.
  , fbCurrentTickedLedgerState :: !(TickedLedgerState blk EmptyMK)
  -- ^ The current ledger state ticked to 'fbCurrentSlotNo'.
  , fbTxs :: ![Validated (GenTx blk)]
  -- ^ The transactions for the ranking block.
  --
  -- The function is passed the prefix of the mempool that will fit within
  -- a valid block; this is a set of transactions that is guaranteed to be
  -- consistent with the ledger state 'fbCurrentTickedLedgerState' and
  -- with each other (when applied in order). All of them should be
  -- included in the forged block, since the mempool ensures they can fit.
  --
  -- NOTE: do not refer to the consensus or ledger config in the closure,
  -- because they might contain an @EpochInfo Identity@, which will be
  -- incorrect when used as part of the hard fork combinator. Use the
  -- given 'fbConfig' instead, as it is guaranteed to be correct
  -- even when used as part of the hard fork combinator.
  --
  -- PRECONDITION: 'checkCanForge' returned @Right ()@.
  , fbEbTxs :: ![Validated (GenTx blk)]
  -- ^ The transactions for the endorser block.
  -- 'Ouroboros.Consensus.Mempool.API.snapshotPartitionWithInitialPayload'
  -- selects them after 'fbTxs', up to the endorser-block capacity. They are in
  -- mempool order.
  --
  -- If you apply 'fbTxs' to 'fbCurrentTickedLedgerState', these transactions
  -- then apply in order without errors.
  , fbIsLeader :: !(IsLeader (BlockProtocol blk))
  -- ^ Proof that the node is the slot leader.
  , fbLeiosCert :: !(Maybe LeiosCert)
  -- ^ The certificate of the endorser block the block's predecessor announced,
  -- if the block certifies it. Such a block carries no transactions of its own,
  -- so 'fbTxs' and 'fbEbTxs' are then empty. Always 'Nothing' for a @blk@ that
  -- does not support Leios.
  }

{-------------------------------------------------------------------------------
  ForgeBlockResult
-------------------------------------------------------------------------------}

-- | The result of 'forgeBlock'.
data ForgeBlockResult blk = ForgeBlockResult
  { rankingBlock :: !blk
  -- ^ The forged block.
  , endorserBlock :: !(Maybe ForgedEndorserBlock)
  -- ^ The endorser block that 'rankingBlock' announces. 'forgeBlock' builds
  -- it from 'fbEbTxs'. A @blk@ that does not support Leios returns 'Nothing'.
  }
  deriving stock Functor
