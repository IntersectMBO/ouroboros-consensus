{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | The node's node-to-client encoding of 'LocalTxMonitorTx', at the Cardano
-- block, against the CDDL.
module Test.Consensus.Cardano.LocalTxMonitorTx (tests) where

import qualified Cardano.Ledger.Api as L
import Cardano.Ledger.Core (TopTx, Tx)
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Codec.CBOR.Write (toStrictByteString)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.SOP.Strict (NS (..))
import Lens.Micro ((&), (.~))
import Ouroboros.Consensus.Byron.Ledger.Mempool (LocalTxMonitorTx (ByronLocalTxMonitorTx))
import Ouroboros.Consensus.Cardano.Block
  ( CardanoBlock
  , GenTx
    ( GenTxAllegra
    , GenTxAlonzo
    , GenTxBabbage
    , GenTxByron
    , GenTxConway
    , GenTxDijkstra
    , GenTxMary
    , GenTxShelley
    )
  , StandardCrypto
  )
import Ouroboros.Consensus.Cardano.Node ()
import Ouroboros.Consensus.HardFork.Combinator
  ( LocalTxMonitorTx (HardForkLocalTxMonitorTx)
  , OneEraLocalTxMonitorTx (..)
  )
import Ouroboros.Consensus.Node.NetworkProtocolVersion
  ( SupportedNetworkProtocolVersion (supportedNodeToClientVersions)
  )
import Ouroboros.Consensus.Node.Serialisation (encodeNodeToClient)
import Ouroboros.Consensus.Shelley.Ledger.Mempool
  ( GenTx (ShelleyTx)
  , LocalTxMonitorTx (ShelleyLocalTxMonitorTx)
  )
import qualified Test.Consensus.Cardano.Examples as Cardano.Examples
import Test.Tasty
import Test.Util.Serialisation.CDDL (cddlTestCase)
import Test.Util.Serialisation.Examples (Examples (..))

type Blk = CardanoBlock StandardCrypto

tests :: TestTree
tests =
  testGroup
    "LocalTxMonitorTx"
    [ testGroup
        (unwords $ filter (not . null) [fromMaybe "unlabelled" label, variant, "at", show version])
        [ cddlTestCase
            (pure $ toStrictByteString $ encodeNodeToClient Cardano.Examples.codecConfig blockVersion monitorTx)
            "ntclocaltxmonitortx.cddl"
            "tx"
        ]
    | (version, blockVersion) <- Map.toList $ supportedNodeToClientVersions (Proxy @Blk)
    , (label, genTx) <- exampleGenTx Cardano.Examples.examples
    , (variant, monitorTx) <- monitorTxsFor genTx
    ]

-- | The transactions a node can serve for a mempool transaction. From Alonzo
-- on, the mempool admits a peer's transaction whose scripts fail, flagged
-- phase-2 invalid, so each such era is served with either verdict. Up to
-- Conway the verdict travels in the mempool form of the transaction; from
-- Dijkstra on, in its block form.
monitorTxsFor :: GenTx Blk -> [(String, LocalTxMonitorTx Blk)]
monitorTxsFor genTx = case genTx of
  GenTxByron tx -> [("", inject $ Z (ByronLocalTxMonitorTx tx))]
  GenTxShelley (ShelleyTx _ tx) -> [("", inject $ S (Z (ShelleyLocalTxMonitorTx tx)))]
  GenTxAllegra (ShelleyTx _ tx) -> [("", inject $ S (S (Z (ShelleyLocalTxMonitorTx tx))))]
  GenTxMary (ShelleyTx _ tx) -> [("", inject $ S (S (S (Z (ShelleyLocalTxMonitorTx tx)))))]
  GenTxAlonzo (ShelleyTx _ tx) ->
    [ (verdict, inject $ S (S (S (S (Z (ShelleyLocalTxMonitorTx (UnsafeMkMempoolTx withVerdict)))))))
    | (verdict, withVerdict) <- withEitherVerdict (unwrapMempoolTx tx)
    ]
  GenTxBabbage (ShelleyTx _ tx) ->
    [ (verdict, inject $ S (S (S (S (S (Z (ShelleyLocalTxMonitorTx (UnsafeMkMempoolTx withVerdict))))))))
    | (verdict, withVerdict) <- withEitherVerdict (unwrapMempoolTx tx)
    ]
  GenTxConway (ShelleyTx _ tx) ->
    [ ( verdict
      , inject $ S (S (S (S (S (S (Z (ShelleyLocalTxMonitorTx (UnsafeMkMempoolTx withVerdict))))))))
      )
    | (verdict, withVerdict) <- withEitherVerdict (unwrapMempoolTx tx)
    ]
  GenTxDijkstra (ShelleyTx _ tx) ->
    [ (verdict, inject $ S (S (S (S (S (S (S (Z (ShelleyLocalTxMonitorTx withVerdict)))))))))
    | (verdict, withVerdict) <- withEitherVerdict (unwrapMempoolTx tx)
    ]
 where
  inject = HardForkLocalTxMonitorTx . OneEraLocalTxMonitorTx

withEitherVerdict :: L.AlonzoEraTx era => Tx TopTx era -> [(String, Tx TopTx era)]
withEitherVerdict tx =
  [ (show isPhase2Valid, tx & L.isPhase2ValidTxL .~ isPhase2Valid)
  | isPhase2Valid <- [L.Phase2Valid, L.Phase2Invalid]
  ]
