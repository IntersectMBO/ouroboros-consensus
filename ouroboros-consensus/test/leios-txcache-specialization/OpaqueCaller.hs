module OpaqueCaller (makeFast, makeSlow) where

import Data.Word (Word64)
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16)
import Ouroboros.Consensus.Leios.TxCache.API
import Ouroboros.Consensus.Leios.TxCache.Optimized
  ( newHashTableLeiosTxCache
  , newHashTableLeiosTxCacheSlowForBenchmark
  )
import Ouroboros.Consensus.Util.IOLike (IOLike)

-- Both callers remain polymorphic, as initNodeKernel does.
makeFast
  , makeSlow ::
    IOLike m =>
    Int -> Word64 -> Word64 -> m (LeiosTxCache m () VersionWord16 PackedEndorserBlock)
{-# OPAQUE makeFast #-}
makeFast = newHashTableLeiosTxCache
{-# OPAQUE makeSlow #-}
makeSlow = newHashTableLeiosTxCacheSlowForBenchmark
