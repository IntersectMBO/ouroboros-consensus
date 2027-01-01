module Ouroboros.Consensus.Tracing.TipParent (tipParentHash) where

import qualified Ouroboros.Network.AnchoredFragment as AF
import Ouroboros.Network.Block (ChainHash, HasHeader)

-- | The previous selection can end on another fork or several headers
-- behind the new tip. The new fragment contains the actual predecessor,
-- possibly as its anchor. Keep the existing fallback if no header is present.
tipParentHash ::
  HasHeader h =>
  AF.AnchoredFragment h ->
  AF.AnchoredFragment h ->
  ChainHash h
tipParentHash old new =
  case AF.head new of
    Left _ -> AF.headHash old
    Right _ -> AF.headHash (AF.dropNewest 1 new)
