{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Ouroboros.Consensus.BlockchainTime.API
  ( BlockchainTime (..)
  , CurrentSlot (..)
  , knownSlotWatcher
  , waitForSlot
  ) where

import Cardano.Slotting.Time (RelativeTime)
import GHC.Generics (Generic)
import NoThunks.Class (OnlyCheckWhnfNamed (..))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.STM (Watcher (..))

{-------------------------------------------------------------------------------
  API
-------------------------------------------------------------------------------}

-- | Blockchain time
--
-- When we run the blockchain, there is a single, global time. We abstract over
-- this here to allow to query this time (in terms of the current slot), and
-- execute an action each time we advance a slot.
data BlockchainTime m = BlockchainTime
  { getCurrentSlot :: STM m CurrentSlot
  -- ^ Get current slot
  }
  deriving
    NoThunks
    via OnlyCheckWhnfNamed "BlockchainTime" (BlockchainTime m)

data CurrentSlot
  = -- | The current slot is known, and so is its wall-clock onset
    CurrentSlot !SlotNo !RelativeTime
  | -- | The current slot is not yet known
    --
    -- This only happens when the tip of the ledger is so far behind that we
    -- lack the information necessary to translate the current 'UTCTime' into a
    -- 'SlotNo'. This should only be the case during syncing.
    CurrentSlotUnknown
  deriving stock (Generic, Show)
  deriving anyclass NoThunks

{-------------------------------------------------------------------------------
  Derived functionality
-------------------------------------------------------------------------------}

-- | Watches for changes in the current slot
--
-- The action will not be called until the current slot becomes known
-- (if the tip of our ledger is too far away from the current wallclock time,
-- we may not know what the current 'SlotNo' is).
knownSlotWatcher ::
  forall m.
  IOLike m =>
  BlockchainTime m ->
  -- | Action to execute, given the current slot and its wall-clock onset
  (SlotNo -> RelativeTime -> m ()) ->
  Watcher m (SlotNo, RelativeTime) SlotNo
knownSlotWatcher btime notify =
  Watcher
    { wFingerprint = fst
    , wInitial = Nothing
    , wNotify = uncurry notify
    , wReader = getCurrentSlot'
    }
 where
  getCurrentSlot' :: STM m (SlotNo, RelativeTime)
  getCurrentSlot' = do
    mSlot <- getCurrentSlot btime
    case mSlot of
      CurrentSlotUnknown -> retry
      CurrentSlot s onset -> return (s, onset)

-- | Wait until the given slot has begun, and give the current slot: the given
-- one, or a later one if called late.
waitForSlot :: IOLike m => BlockchainTime m -> SlotNo -> STM m SlotNo
waitForSlot btime slot =
  getCurrentSlot btime >>= \case
    CurrentSlot s _ | s >= slot -> pure s
    _ -> retry
