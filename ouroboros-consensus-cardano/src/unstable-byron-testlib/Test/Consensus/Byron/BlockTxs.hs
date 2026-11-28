{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The transactions of a Byron block, as tests and tools see them.
module Test.Consensus.Byron.BlockTxs
  ( GenBlockTx (ByronBlockTx)
  , countByronGenTxs
  ) where

import qualified Cardano.Chain.Block as CC
import qualified Cardano.Chain.Delegation as Delegation
import qualified Cardano.Chain.MempoolPayload as CC
import qualified Cardano.Chain.UTxO as Utxo
import qualified Cardano.Chain.Update as Update
import Data.Maybe (maybeToList)
import Data.Word (Word64)
import Ouroboros.Consensus.Byron.Ledger.Block (ByronBlock (..))
import Ouroboros.Consensus.Byron.Ledger.Mempool (GenTx, fromMempoolPayload)
import Test.Util.BlockTxs (GenBlockTx, HasBlockTxs (..))

-- Byron uses the same payloads in blocks and submissions.
newtype instance GenBlockTx ByronBlock = ByronBlockTx (GenTx ByronBlock)
  deriving (Eq, Show)

instance HasBlockTxs ByronBlock where
  extractTxs blk = case byronBlockRaw blk of
    -- EBBs don't contain transactions
    CC.ABOBBoundary _ebb -> []
    CC.ABOBBlock regularBlk ->
      ByronBlockTx . fromMempoolPayload
        <$> maybeToList proposal <> votes <> dlgs <> txs
     where
      body = CC.blockBody regularBlk

      txs = CC.MempoolTx <$> Utxo.aUnTxPayload (CC.bodyTxPayload body)
      proposal = CC.MempoolUpdateProposal <$> Update.payloadProposal (CC.bodyUpdatePayload body)
      votes = CC.MempoolUpdateVote <$> Update.payloadVotes (CC.bodyUpdatePayload body)
      dlgs = CC.MempoolDlg <$> Delegation.getPayload (CC.bodyDlgPayload body)

  blockTxToMempoolTx (ByronBlockTx tx) = tx

-- | Count all (generalized) transactions in the block
countByronGenTxs :: ByronBlock -> Word64
countByronGenTxs = fromIntegral . length . extractTxs
