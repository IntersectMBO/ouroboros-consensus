{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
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

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.SOP.BasicFunctors (I (..), K (..), unI)
import Data.SOP.Constraint (All)
import Data.SOP.Index (Index, hcimap, injectNS)
import Data.SOP.Strict (NS (..), hcmap, hcollapse)
import Ouroboros.Consensus.HardFork.Combinator
  ( GenTx (HardForkGenTx)
  , HardForkBlock (..)
  , OneEraBlock (..)
  , OneEraGenTx (..)
  )
import Ouroboros.Consensus.HardFork.Combinator.Embed.Unary (Isomorphic (..))

-- | A full generalized transaction as it appears in a block.
--
-- This keeps the block representation, including a producer's phase-2 validity
-- flag. Converting to 'GenTx' selects submission semantics, which may discard
-- such information. This type does not assert that the transaction or its
-- containing block has been validated.
type GenBlockTx :: Type -> Type
data family GenBlockTx blk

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

newtype OneEraGenBlockTx xs = OneEraGenBlockTx {getOneEraGenBlockTx :: NS GenBlockTx xs}

-- | Full transactions retain the era of the block they were extracted from.
newtype instance GenBlockTx (HardForkBlock xs) = HardForkGenBlockTx
  { getHardForkGenBlockTx :: OneEraGenBlockTx xs
  }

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

instance Isomorphic GenBlockTx where
  project (HardForkGenBlockTx (OneEraGenBlockTx (Z tx))) = tx
  inject = HardForkGenBlockTx . OneEraGenBlockTx . Z
