{-# LANGUAGE NamedFieldPuns #-}

-- | The bytes the chain has freshly announced to this node: one monotone
-- counter, read by the egress scheduler's credit buckets, which refill by what
-- the chain announces rather than by a clock.
--
-- Two things add to it, each once and only while fresh:
--
-- * an adopted block, by its size plus the size of the endorser block its
--   header announces, if any ('adoptedBytes'): adoption counts each block
--   once, only once it is validated and servable, and only one of two
--   equivocating announcements;
-- * an endorser block's closure, the sum of its transactions' sizes, when the
--   node first holds its body ('closureCredit'), since an announcement does not
--   carry it.
--
-- Fresh means at most 'freshWindow' after the slot's wall-clock onset; older
-- blocks and closures are catch-up and refill nothing. Both halves judge by
-- that one window.
module Ouroboros.Consensus.Leios.FreshBytes
  ( FreshBytes
  , freshWindow
  , newFreshBytes
  , readFreshBytes
  , adoptedBytes
  , addAdopted
  , closureCredit
  , addFresh
  , newestFirst
  , freshMaxBytesFromView
  , maxBlockBodyBytes
  ) where

import Cardano.Slotting.Slot (SlotNo, WithOrigin (..))
import Control.Monad (when)
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Time.Clock (NominalDiffTime)
import Data.Word (Word64)
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime, diffRelTime)
import Ouroboros.Consensus.Leios.Acquisitions (AcquiredFrom (..))
import Ouroboros.Consensus.Leios.Protocol (LeiosLedgerView (..), LeiosProtocol (..))
import Ouroboros.Consensus.Protocol.Abstract (LedgerView)
import Ouroboros.Consensus.Util.IOLike
import qualified Ouroboros.Network.AnchoredFragment as AF
import Ouroboros.Network.Block (HasHeader)

-- | How long after its slot's onset a block or a closure still refills: the
-- certification span under the current parameters (14 s) plus about 5 s for
-- the announcing block to propagate.
freshWindow :: NominalDiffTime
freshWindow = 20

-- | The window, the counter and the newest adopted slot it has considered.
data FreshBytes m = FreshBytes
  { fbWindow :: !NominalDiffTime
  , fbBytes :: !(StrictTVar m Word64)
  , fbLastSlot :: !(StrictTVar m (WithOrigin SlotNo))
  }

-- | A counter at zero with the given window, considering only blocks after
-- the given slot, the chain's tip when the node starts, so a restart refills
-- nothing.
newFreshBytes :: IOLike m => NominalDiffTime -> WithOrigin SlotNo -> m (FreshBytes m)
newFreshBytes fbWindow tip = FreshBytes fbWindow <$> newTVarIO 0 <*> newTVarIO tip

readFreshBytes :: IOLike m => FreshBytes m -> STM m Word64
readFreshBytes = readTVar . fbBytes

-- | The bytes a newly adopted chain adds, and the newest slot considered after
-- it. The chain comes newest first, each block with its age, which grows
-- along it; the walk stops at the first block past the window, so a
-- long-adopted chain costs nothing to read again. A block counts if it is
-- within the window and its slot is above the last considered. Keyed by slot,
-- not hash, so nothing needs pruning: a block re-adopted after a rollback, or
-- a fork's block at or below a slot already considered, is not counted again,
-- which only ever undercounts.
adoptedBytes ::
  NominalDiffTime ->
  WithOrigin SlotNo ->
  -- | The chain's blocks, newest first: slot, age and bytes
  [(SlotNo, NominalDiffTime, Int)] ->
  (Int, WithOrigin SlotNo)
adoptedBytes window lastSlot chain =
  ( sum [n | (s, _, n) <- takeWhile (\(_, age, _) -> age <= window) chain, At s > lastSlot]
  , case chain of
      (s, _, _) : _ -> max lastSlot (At s)
      [] -> lastSlot
  )

-- | Add what 'adoptedBytes' finds. Only a change is written, since the egress rule reads the total in
-- transactions of its own.
addAdopted ::
  IOLike m => FreshBytes m -> [(SlotNo, NominalDiffTime, Int)] -> STM m ()
addAdopted FreshBytes{fbWindow, fbBytes, fbLastSlot} chain = do
  lastSlot <- readTVar fbLastSlot
  let (n, lastSlot') = adoptedBytes fbWindow lastSlot chain
  when (lastSlot' /= lastSlot) $ writeTVar fbLastSlot lastSlot'
  when (n > 0) $ modifyTVar fbBytes (+ fromIntegral n)

-- | What an endorser block's closure adds when the node first holds the
-- body, at @now@: all of its bytes if the node forged it, or if an
-- announcement gave its slot's onset and that is at most the window ago;
-- nothing otherwise, for a body fetched for catch-up or for a certificate
-- alone.
closureCredit ::
  NominalDiffTime ->
  -- | now
  RelativeTime ->
  AcquiredFrom ->
  -- | the closure's bytes
  Int ->
  Int
closureCredit window now from bytes
  | fresh = bytes
  | otherwise = 0
 where
  fresh = case from of
    AcquiredForged -> True
    AcquiredFetched (SJust onset) -> now `diffRelTime` onset <= window
    AcquiredFetched SNothing -> False

-- | Add bytes; only a change is written.
addFresh :: IOLike m => FreshBytes m -> Int -> STM m ()
addFresh FreshBytes{fbBytes} n = when (n > 0) $ modifyTVar fbBytes (+ fromIntegral n)

-- | The fragment's blocks newest first, lazily, so a walk that stops early
-- (as 'adoptedBytes' does at the first block past the window) never builds
-- the whole list the way 'AF.toNewestFirst' does. 'AF.head' is the newest
-- block; 'AF.last' is the oldest.
newestFirst :: HasHeader b => AF.AnchoredFragment b -> [b]
newestFirst af = case AF.head af of
  Left _anchor -> []
  Right b -> b : newestFirst (AF.dropNewest 1 af)

-- | The most bytes one announcement can carry under a ledger view: the block
-- body at its maximum, plus, where the view has Leios, an endorser block and
-- its closure at theirs. Diffusion sizes its egress credit buckets by it.
freshMaxBytesFromView :: LeiosProtocol p => proxy p -> LedgerView p -> Int
freshMaxBytesFromView p lv =
  maybe maxBlockBodyBytes fromIntegral (getMaxBlockBodySize p lv)
    + maybe 0 leiosMaxBytes (getLeiosLedgerView p lv)
 where
  leiosMaxBytes llv = fromIntegral (llvMaxEbBodySize llv) + fromIntegral (llvMaxEbTxsSize llv)

-- | The block body's maximum for a view that does not carry it, as Byron's
-- and the mock protocols' do not: mainnet's parameter at the time of writing.
maxBlockBodyBytes :: Int
maxBlockBodyBytes = 90112
