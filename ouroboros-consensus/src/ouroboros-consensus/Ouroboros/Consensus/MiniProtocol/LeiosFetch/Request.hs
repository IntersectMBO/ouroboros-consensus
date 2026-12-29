{-# LANGUAGE DataKinds #-}

-- | Immutable reply-validation context, retained even after another copy wins.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Request (LeiosFetchRequest (..), LeiosBlockRequest (..), LeiosBlockTxsRequest (..)) where

import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , LeiosEbByteSizes
  , LeiosPoint
  , SizeRole (..)
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs

data LeiosFetchRequest
  = LeiosBlockRequest LeiosBlockRequest
  | LeiosBlockTxsRequest LeiosBlockTxsRequest

-- | A request for an endorser block's body.
data LeiosBlockRequest = MkLeiosBlockRequest
  { lbrPoint :: !LeiosPoint
  , lbrOfferedSize :: !BytesSize
  -- ^ The size the peer offered this endorser block at; not sent, but used by
  -- the reply handler.
  , lbrEbBounds :: !(LeiosEbByteSizes SizeLimit)
  -- ^ The ledger's bounds on this block; not sent, but used by the reply
  -- handler.
  }

-- | One job per reply. The sender derives the wire bitmap from the job's
-- offsets. The receiver keeps its byte count and commitment so it can
-- check the reply without retaining the body.
data LeiosBlockTxsRequest
  = MkLeiosBlockTxsRequest !LeiosPoint !Jobs.LeiosJobId !Jobs.LeiosJob
