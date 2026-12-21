{-# LANGUAGE BangPatterns #-}

-- | Count each acquired transaction offset once. Retries and framing
-- belong to wire traffic. See @docs/fetch-policy/leiosfetch-improved.md#tracing@.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Coverage
  ( Coverage
  , ClosureSummary (..)
  , beginCoverage
  , beginForgedCoverage
  , confirmJob
  , finishCoverage
  ) where

import Data.Word (Word32, Word64)

-- | Confirmed acquisition origins, counted once per target offset. Network
-- payload counts the first settled job for each disjoint set of offsets.
-- It can include bytes already present in SQLite. Local DB/mempool
-- fills and the remaining bytes supplied by our own forge stay local.
data ClosureSummary = ClosureSummary
  { closureTotalBytes :: !Word64
  , closureLocalBytes :: !Word64
  , closureNetworkBytes :: !Word64
  , closureNetworkTransactions :: !Word32
  , closureMissingAtBodyBytes :: !(Maybe Word64)
  -- ^ Missing after DB fills and the bounded mempool pass; unknown if the
  -- acquisition began solely at the forge.
  , closureCompletedByForge :: !Bool
  }
  deriving (Eq, Show)

-- | Only unfinished points need counters. Jobs partition the missing
-- offsets once per point, so deleting a job already deduplicates copies.
data Coverage = Coverage !Word64 !(Maybe Word64) !Word64 !Word32
  deriving (Eq, Show)

beginCoverage :: Word64 -> Word64 -> Maybe Coverage
beginCoverage total locallyHeld
  | locallyHeld > total = Nothing
  | otherwise =
      let !missing = total - locallyHeld in Just (Coverage total (Just missing) 0 0)

beginForgedCoverage :: Word64 -> Coverage
beginForgedCoverage total = Coverage total Nothing 0 0

-- | Call only when removing a still-present job after a validated write.
confirmJob :: Word32 -> Word32 -> Coverage -> Maybe Coverage
confirmJob bytes count (Coverage total missing network txs)
  | Just bound <- missing
  , next <= bound
  , count <= maxBound - txs =
      Just (Coverage total missing next (txs + count))
  | otherwise = Nothing
 where
  next = network + fromIntegral bytes

-- | A forge can supply the remaining bytes. Otherwise every byte missing
-- when the body landed must be accounted for by a completed job.
finishCoverage :: Bool -> Coverage -> Maybe ClosureSummary
finishCoverage forged (Coverage total missing network txs)
  | forged || missing == Just network =
      Just (ClosureSummary total (total - network) network txs missing forged)
  | otherwise = Nothing
