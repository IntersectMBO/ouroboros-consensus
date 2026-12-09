{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Ouroboros.Consensus.Block.SupportsProtocol
  ( BlockSupportsProtocol (..)
  , announcedEb
  , selectView
  ) where

import Data.Proxy (Proxy (..))
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.Block.Abstract
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement (..), LeiosProtocol (..))
import Ouroboros.Consensus.Leios.Types (LeiosPoint (..))
import Ouroboros.Consensus.Protocol.Abstract

{-------------------------------------------------------------------------------
  Supported blocks
-------------------------------------------------------------------------------}

-- | Evidence that a block supports its protocol
class
  ( GetHeader blk
  , GetPrevHash blk
  , ConsensusProtocol (BlockProtocol blk)
  , LeiosProtocol (BlockProtocol blk)
  , NoThunks (Header blk)
  , NoThunks (BlockConfig blk)
  , NoThunks (CodecConfig blk)
  , NoThunks (StorageConfig blk)
  ) =>
  BlockSupportsProtocol blk
  where
  validateView ::
    BlockConfig blk ->
    Header blk ->
    ValidateView (BlockProtocol blk)

  tiebreakerView ::
    BlockConfig blk ->
    Header blk ->
    TiebreakerView (BlockProtocol blk)
  -- Default chain selection just looks at longest chains
  default tiebreakerView ::
    TiebreakerView (BlockProtocol blk) ~ NoTiebreaker =>
    BlockConfig blk ->
    Header blk ->
    TiebreakerView (BlockProtocol blk)
  tiebreakerView _ _ = NoTiebreaker

  projectChainOrderConfig ::
    BlockConfig blk ->
    ChainOrderConfig (SelectView (BlockProtocol blk))
  default projectChainOrderConfig ::
    ChainOrderConfig (SelectView (BlockProtocol blk)) ~ () =>
    BlockConfig blk ->
    ChainOrderConfig (SelectView (BlockProtocol blk))
  projectChainOrderConfig _ = ()

selectView ::
  BlockSupportsProtocol blk =>
  BlockConfig blk ->
  Header blk ->
  SelectView (BlockProtocol blk)
selectView bcfg hdr =
  SelectView
    { svBlockNo = blockNo hdr
    , svTiebreakerView = tiebreakerView bcfg hdr
    }

-- | The endorser block a header announces, if any.
announcedEb ::
  forall blk.
  BlockSupportsProtocol blk =>
  BlockConfig blk ->
  Header blk ->
  Maybe LeiosPoint
announcedEb bcfg hdr =
  MkLeiosPoint (blockSlot hdr) . announcementEbHash
    <$> getLeiosAnnouncement (Proxy @(BlockProtocol blk)) (validateView bcfg hdr)
