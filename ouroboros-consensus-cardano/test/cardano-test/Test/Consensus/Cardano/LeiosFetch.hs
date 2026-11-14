{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

-- | The node's LeiosFetch codec against the CDDL.
module Test.Consensus.Cardano.LeiosFetch (tests) where

import Cardano.Base.Bytes (byteArrayToByteString)
import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (bodyTxL, certsTxBodyL, originalBytes)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.TxBody (subTransactionsTxBodyL)
import Cardano.Ledger.MempoolTx (MempoolTx, unwrapMempoolTx)
import Cardano.Protocol.Crypto (StandardCrypto)
import Codec.CBOR.Read (DeserialiseFailure)
import Control.Monad.Except (runExcept)
import Data.ByteString.Lazy (ByteString, toStrict)
import qualified Data.ByteString.Short as SBS
import qualified Data.IntSet.NonEmpty as NEIntSet
import qualified Data.List.NonEmpty as NEList
import qualified Data.Text as T
import qualified Data.Vector.Strict as V
import Lens.Micro ((&), (.~))
import Network.TypedProtocol.Codec (AnyMessage (..), Codec, CodecF (..))
import Ouroboros.Consensus.Block (SlotNo (..))
import Ouroboros.Consensus.Cardano.Block (CardanoBlock, pattern GenTxConway, pattern GenTxDijkstra)
import Ouroboros.Consensus.Cardano.Node ()
import Ouroboros.Consensus.Ledger.SupportsMempool
  ( LedgerSupportsMempool (txLeiosMemoizedHashAndBytes)
  )
import Ouroboros.Consensus.Leios.Types
  ( EndorserBlock
  , LeiosPoint (..)
  , LeiosTx (..)
  , Serialised
  , decodeLeiosPoint
  , decodeLeiosTx
  , decodeSerialisedEndorserBlock
  , encodeLeiosPoint
  , encodeLeiosTx
  , encodeSerialisedEndorserBlock
  , maxTxsPerEndorserBlock
  , mkEndorserBlock
  , serialiseEndorserBlock
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type
import Ouroboros.Consensus.Shelley.Ledger.Mempool (mkShelleyTx)
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Test.Cardano.Ledger.Conway.Arbitrary ()
import Test.Cardano.Ledger.Dijkstra.Arbitrary ()
import Test.Cardano.Ledger.Dijkstra.Examples (exampleDijkstraTx)
import Test.Tasty
import Test.Tasty.QuickCheck
import Test.Util.Serialisation.CDDL (cddlTest, isCDDLCDisabled)

tests :: TestTree
tests =
  testGroup "LeiosFetch" $
    [ testProperty
        "hard-fork projection preserves exact whole Leios bytes"
        (withNumTests 10 prop_exactLocalProjection)
    , testProperty "hard-fork projection stays inert for Conway" (withNumTests 10 prop_noConwayProjection)
    ]
      <> [ testProperty "the node's codec encodes each message as the CDDL specifies" $
             prop_nodeCodecMatchesCDDL
         | not isCDDLCDisabled
         ]

prop_nodeCodecMatchesCDDL :: Property
prop_nodeCodecMatchesCDDL =
  forAll genMessage $ \(AnyMessage msg) ->
    ioProperty $ do
      result <-
        cddlTest
          (pure $ toStrict $ encode nodeCodec msg)
          "ntnleiosfetch.cddl"
          (T.pack "leiosFetchMessage")
      pure $ either (`counterexample` False) (const $ property True) result
 where
  nodeCodec ::
    Codec (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx) DeserialiseFailure IO ByteString
  nodeCodec =
    codecLeiosFetch
      maxTxsPerEndorserBlock
      encodeLeiosPoint
      decodeLeiosPoint
      encodeSerialisedEndorserBlock
      decodeSerialisedEndorserBlock
      encodeLeiosTx
      decodeLeiosTx

  genMessage =
    oneof
      [ pure $ AnyMessage MsgDone
      , AnyMessage . MsgLeiosBlockRequest <$> genPoint
      , AnyMessage . MsgLeiosBlock <$> genEb
      , fmap AnyMessage $ MsgLeiosBlockTxsRequest <$> genPoint <*> genTxsBitmap
      , -- non-empty: a request always names at least one tx, so a conforming
        -- reply carries at least one
        AnyMessage . MsgLeiosBlockTxs . V.fromList <$> listOf1 (pure tx)
      ]

  genPoint = MkLeiosPoint <$> (SlotNo <$> arbitrary) <*> genHash

  -- a non-empty set of tx offsets within the bitmap's width, as the bitmap
  -- requires
  genTxsBitmap = do
    let genOffset = chooseInt (0, maxTxsPerEndorserBlock - 1)
    offset <- genOffset
    offsets <- listOf genOffset
    either (error . show) pure $
      runExcept $
        txsBitmapFromTxIndices maxTxsPerEndorserBlock $
          NEIntSet.fromList (offset NEList.:| offsets)

  genEb = serialiseEndorserBlock . mkEndorserBlock <$> listOf1 ((,) <$> genHash <*> arbitrary)

  -- As the forge writes it, but without certificates and sub-transactions.
  --
  -- FIXME Workaround for a cuddle bug: it rejects an optional entry in a group
  -- spliced into an array, as the bls_key of the pool registrations, here and
  -- in the sub-transactions, although they match the CDDL.
  tx =
    MkLeiosTx . originalBytes $
      exampleDijkstraTx
        & bodyTxL . certsTxBodyL .~ mempty
        & bodyTxL . subTransactionsTxBodyL .~ mempty

  genHash = UnsafeHash . SBS.pack <$> vectorOf 32 arbitrary

prop_exactLocalProjection :: MempoolTx DijkstraEra -> Property
prop_exactLocalProjection tx =
  ( byteArrayToByteString . snd
      <$> txLeiosMemoizedHashAndBytes @(CardanoBlock StandardCrypto) (GenTxDijkstra (mkShelleyTx tx))
  )
    === Just (originalBytes (unwrapMempoolTx tx))

prop_noConwayProjection :: MempoolTx ConwayEra -> Property
prop_noConwayProjection tx =
  ( byteArrayToByteString . snd
      <$> txLeiosMemoizedHashAndBytes @(CardanoBlock StandardCrypto) (GenTxConway (mkShelleyTx tx))
  )
    === Nothing
