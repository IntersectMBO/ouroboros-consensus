{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}

module Test.Consensus.Shelley.LocalTxMonitorTx (tests) where

import qualified Cardano.Ledger.Api as L
import Cardano.Ledger.Core (TopTx, Tx)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.MempoolTx (unwrapMempoolTx)
import Cardano.Protocol.Crypto (StandardCrypto)
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Write (toLazyByteString)
import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as Lazy
import Data.Maybe (fromMaybe)
import Data.SOP.Strict (NS (..))
import Lens.Micro ((&), (.~), (^.))
import Ouroboros.Consensus.Block (CodecConfig)
import Ouroboros.Consensus.Byron.Ledger.Mempool (LocalTxMonitorTx (ByronLocalTxMonitorTx))
import Ouroboros.Consensus.Cardano.Block
  ( CardanoBlock
  , CardanoEras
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
  )
import Ouroboros.Consensus.Cardano.Node (pattern CardanoNodeToClientVersion19)
import Ouroboros.Consensus.HardFork.Combinator
  ( LocalTxMonitorTx (HardForkLocalTxMonitorTx)
  , OneEraLocalTxMonitorTx (..)
  )
import Ouroboros.Consensus.Node.NetworkProtocolVersion (BlockNodeToClientVersion)
import Ouroboros.Consensus.Node.Serialisation (SerialiseNodeToClient (..))
import Ouroboros.Consensus.Shelley.HFEras (StandardConwayBlock, StandardDijkstraBlock)
import Ouroboros.Consensus.Shelley.Ledger.Config (CodecConfig (ShelleyCodecConfig))
import Ouroboros.Consensus.Shelley.Ledger.Mempool
  ( GenTx (ShelleyTx)
  , LocalTxMonitorTx (ShelleyLocalTxMonitorTx)
  )
import Ouroboros.Consensus.Shelley.Node.Serialisation ()
import qualified Test.Consensus.Cardano.Examples as Cardano
import Test.Consensus.Shelley.Examples (examplesConway, examplesDijkstra)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Util.Serialisation.Examples (Examples, Labelled)
import qualified Test.Util.Serialisation.Examples as Examples

tests :: TestTree
tests =
  testGroup
    "LocalTxMonitorTx"
    [ testCase "a Dijkstra transaction keeps either phase-2 flag through node-to-client" $
        forM_ [L.Phase2Valid, L.Phase2Invalid] $ \isPhase2Valid -> do
          let monitorTx = ShelleyLocalTxMonitorTx (invalidDijkstraTx & L.isPhase2ValidTxL .~ isPhase2Valid)
          decoded <- roundTrip dijkstraCodecConfig maxBound monitorTx
          decoded @?= monitorTx
          phase2Validity decoded @?= isPhase2Valid
    , testCase "a Conway transaction is sent with the same bytes as GenTx" $ do
        let genTx@(ShelleyTx _ tx) = example Examples.exampleGenTx examplesConway
            monitorTx :: LocalTxMonitorTx StandardConwayBlock
            monitorTx = ShelleyLocalTxMonitorTx tx
        encodeBytes conwayCodecConfig maxBound monitorTx
          @?= encodeBytes conwayCodecConfig maxBound genTx
    , testGroup
        "pre-Dijkstra monitor replies decode as GenTx"
        [ testCase (fromMaybe "unlabelled" label) $ do
            -- Compare with the old decoder's result: Byron decoding
            -- canonicalizes the transaction's byte annotations.
            expected <- roundTrip Cardano.codecConfig CardanoNodeToClientVersion19 genTx
            let bytes = encodeBytes Cardano.codecConfig CardanoNodeToClientVersion19 monitorTx
            bytes @?= encodeBytes Cardano.codecConfig CardanoNodeToClientVersion19 genTx
            decoded <- decodeBytes Cardano.codecConfig CardanoNodeToClientVersion19 bytes
            decoded @?= expected
        | (label, genTx) <- Examples.exampleGenTx Cardano.examples
        , Just monitorTx <- [preDijkstraMonitorTx genTx]
        ]
    , testCase "a Cardano client decodes a Dijkstra transaction's phase-2 flag" $ do
        decoded <-
          roundTrip
            Cardano.codecConfig
            CardanoNodeToClientVersion19
            (injectDijkstra invalidDijkstraLocalTxMonitorTx)
        case decoded of
          HardForkLocalTxMonitorTx (OneEraLocalTxMonitorTx (S (S (S (S (S (S (S (Z tx))))))))) ->
            phase2Validity tx @?= L.Phase2Invalid
          _ -> assertFailure "decoded in another era than Dijkstra"
    ]

-- Construct the monitor payload independently of its codec, retaining the
-- era tag that an existing Cardano client expects when decoding a 'GenTx'.
preDijkstraMonitorTx ::
  GenTx (CardanoBlock StandardCrypto) -> Maybe (LocalTxMonitorTx (CardanoBlock StandardCrypto))
preDijkstraMonitorTx genTx =
  HardForkLocalTxMonitorTx . OneEraLocalTxMonitorTx <$> case genTx of
    GenTxByron tx -> Just $ Z (ByronLocalTxMonitorTx tx)
    GenTxShelley (ShelleyTx _ tx) -> Just $ S (Z (ShelleyLocalTxMonitorTx tx))
    GenTxAllegra (ShelleyTx _ tx) -> Just $ S (S (Z (ShelleyLocalTxMonitorTx tx)))
    GenTxMary (ShelleyTx _ tx) -> Just $ S (S (S (Z (ShelleyLocalTxMonitorTx tx))))
    GenTxAlonzo (ShelleyTx _ tx) -> Just $ S (S (S (S (Z (ShelleyLocalTxMonitorTx tx)))))
    GenTxBabbage (ShelleyTx _ tx) -> Just $ S (S (S (S (S (Z (ShelleyLocalTxMonitorTx tx))))))
    GenTxConway (ShelleyTx _ tx) -> Just $ S (S (S (S (S (S (Z (ShelleyLocalTxMonitorTx tx)))))))
    GenTxDijkstra _ -> Nothing

invalidDijkstraLocalTxMonitorTx :: LocalTxMonitorTx StandardDijkstraBlock
invalidDijkstraLocalTxMonitorTx = ShelleyLocalTxMonitorTx invalidDijkstraTx

invalidDijkstraTx :: Tx TopTx DijkstraEra
invalidDijkstraTx = unwrapMempoolTx tx & L.isPhase2ValidTxL .~ L.Phase2Invalid
 where
  ShelleyTx _ tx = example Examples.exampleGenTx examplesDijkstra

phase2Validity :: LocalTxMonitorTx StandardDijkstraBlock -> L.IsPhase2Valid
phase2Validity (ShelleyLocalTxMonitorTx tx) = tx ^. L.isPhase2ValidTxL

injectDijkstra ::
  LocalTxMonitorTx StandardDijkstraBlock -> LocalTxMonitorTx (CardanoBlock StandardCrypto)
injectDijkstra =
  HardForkLocalTxMonitorTx . OneEraLocalTxMonitorTx . dijkstraEra
 where
  dijkstraEra :: f StandardDijkstraBlock -> NS f (CardanoEras StandardCrypto)
  dijkstraEra = S . S . S . S . S . S . S . Z

dijkstraCodecConfig :: CodecConfig StandardDijkstraBlock
dijkstraCodecConfig = ShelleyCodecConfig

conwayCodecConfig :: CodecConfig StandardConwayBlock
conwayCodecConfig = ShelleyCodecConfig

roundTrip ::
  SerialiseNodeToClient blk a =>
  CodecConfig blk -> BlockNodeToClientVersion blk -> a -> IO a
roundTrip ccfg version x =
  decodeBytes ccfg version (encodeBytes ccfg version x)

decodeBytes ::
  SerialiseNodeToClient blk a =>
  CodecConfig blk -> BlockNodeToClientVersion blk -> Lazy.ByteString -> IO a
decodeBytes ccfg version bytes =
  case deserialiseFromBytes (decodeNodeToClient ccfg version) bytes of
    Left err -> assertFailure (show err)
    Right (leftover, decoded) -> do
      leftover @?= Lazy.empty
      pure decoded

encodeBytes ::
  SerialiseNodeToClient blk a =>
  CodecConfig blk -> BlockNodeToClientVersion blk -> a -> Lazy.ByteString
encodeBytes ccfg version = toLazyByteString . encodeNodeToClient ccfg version

example :: (Examples blk -> Labelled a) -> Examples blk -> a
example field examples = case field examples of
  (_, x) : _ -> x
  [] -> error "no example"
