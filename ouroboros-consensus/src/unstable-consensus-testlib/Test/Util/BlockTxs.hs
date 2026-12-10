{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The transactions of a block, as tests and tools see them.
--
-- Consensus never needs them: a node takes its transactions from the mempool,
-- not from blocks.
module Test.Util.BlockTxs
  ( GenBlockTx (HardForkGenBlockTx, getHardForkGenBlockTx)
  , HasBlockTxs (..)

    -- * Hard fork combinator
  , OneEraGenBlockTx (..)
  ) where

import Data.Proxy (Proxy (..))
import Data.SOP.BasicFunctors (I (..), K (..), unI)
import Data.SOP.Constraint (All)
import Data.SOP.Index (Index, hcimap, injectNS)
import Data.SOP.Strict (hcmap, hcollapse)
import Ouroboros.Consensus.HardFork.Combinator
  ( GenBlockTx (..)
  , GenTx (HardForkGenTx)
  , HardForkBlock (..)
  , OneEraBlock (..)
  , OneEraGenBlockTx (..)
  , OneEraGenTx (..)
  )

-- | The transactions of a block, and how to resubmit one to a mempool.
class HasBlockTxs blk where
  -- | Return the transactions part of the given block in no particular order.
  extractTxs :: blk -> [GenBlockTx blk]

  -- | Convert a full transaction to a fresh mempool submission. This may discard
  -- block-only information: in Dijkstra the claimed phase-2 validity becomes
  -- @Phase2Valid@, as when decoding a new submission.
  blockTxToMempoolTx :: GenBlockTx blk -> GenTx blk

{-------------------------------------------------------------------------------
  Hard fork combinator
-------------------------------------------------------------------------------}

instance All HasBlockTxs xs => HasBlockTxs (HardForkBlock xs) where
  extractTxs =
    hcollapse
      . hcimap (Proxy @HasBlockTxs) aux
      . getOneEraBlock
      . getHardForkBlock
   where
    aux ::
      HasBlockTxs blk =>
      Index xs blk ->
      I blk ->
      K [GenBlockTx (HardForkBlock xs)] blk
    aux index = K . map (HardForkGenBlockTx . OneEraGenBlockTx . injectNS index) . extractTxs . unI

  blockTxToMempoolTx =
    HardForkGenTx
      . OneEraGenTx
      . hcmap (Proxy @HasBlockTxs) blockTxToMempoolTx
      . getOneEraGenBlockTx
      . getHardForkGenBlockTx
