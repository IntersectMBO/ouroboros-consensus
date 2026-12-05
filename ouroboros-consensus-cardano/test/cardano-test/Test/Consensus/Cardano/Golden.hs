{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Consensus.Cardano.Golden (tests) where

import Ouroboros.Consensus.Cardano.Block
import Ouroboros.Consensus.Cardano.Node
import Ouroboros.Consensus.HardFork.Combinator.Serialisation
import Ouroboros.Consensus.Ledger.Query (QueryVersion)
import Ouroboros.Consensus.Shelley.HFEras ()
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import System.FilePath ((</>))
import Test.Consensus.Cardano.Examples
import Test.Tasty
import Test.Util.Paths
import Test.Util.Serialisation.CDDL
import Test.Util.Serialisation.Golden

tests :: TestTree
tests =
  goldenTest_all
    codecConfig
    ($(getGoldenDir) </> "cardano")
    ( Just $
        CDDLsForDisk
          ("diskstate.cddl", "ledgerState")
          ("diskstate.cddl", "headerStateTip")
          ("diskstate.cddl", "headerStateChainDep")
          ("diskstate.cddl", "extLedgerState")
    )
    ( Just $
        CDDLsForNodeToNode
          ("ntnblock.cddl", "serialisedCardanoBlock")
          ("ntnheader.cddl", "header")
          ("ntntx.cddl", "tx")
          ("ntntxid.cddl", "txId")
    )
    examples

instance
  CardanoHardForkConstraints c =>
  ToGoldenDirectory (HardForkNodeToNodeVersion (CardanoEras c))
  where
  toGoldenDirectory v = case v of
    CardanoNodeToNodeVersion1 -> "CardanoNodeToNodeVersion1"
    CardanoNodeToNodeVersion2 -> "CardanoNodeToNodeVersion2"
    _ -> error $ "Unknown version: " <> show v

instance
  CardanoHardForkConstraints c =>
  ToGoldenDirectory (QueryVersion, HardForkNodeToClientVersion (CardanoEras c))
  where
  toGoldenDirectory (queryVersion, blockVersion) =
    show queryVersion </> case blockVersion of
      CardanoNodeToClientVersion19 -> "CardanoNodeToClientVersion19"
      CardanoNodeToClientVersion20 -> "CardanoNodeToClientVersion20"
      _ -> error $ "Unknown version: " <> show blockVersion
