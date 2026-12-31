{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeApplications #-}

-- | The node's LeiosFetch codec against the CDDL.
module Test.Consensus.Cardano.LeiosFetch (tests) where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Ledger.Binary (DecoderError, decCBOR, decodeFullAnnotator)
import Cardano.Ledger.Core (TopTx, Tx, bodyTxL, certsTxBodyL, eraProtVerLow)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.TxBody (subTransactionsTxBodyL)
import Cardano.Ledger.Hashes (originalBytes)
import qualified Codec.CBOR.Encoding as CBOR
import Codec.CBOR.Read (DeserialiseFailure)
import qualified Codec.CBOR.Write as CBOR
import Control.Monad.Except (runExcept)
import qualified Data.ByteString as BS
import Data.ByteString.Lazy (ByteString, fromStrict, toStrict)
import qualified Data.ByteString.Short as SBS
import qualified Data.IntSet.NonEmpty as NEIntSet
import qualified Data.List.NonEmpty as NEList
import qualified Data.Text as T
import qualified Data.Vector.Strict as V
import Lens.Micro ((&), (.~))
import Network.TypedProtocol.Codec (AnyMessage (..), Codec, CodecF (..))
import Ouroboros.Consensus.Block (SlotNo (..))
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
import Test.Cardano.Ledger.Dijkstra.Examples (exampleDijkstraTx)
import Test.Tasty
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck
import Test.Util.Serialisation.CDDL (cddlTest, isCDDLCDisabled)

tests :: TestTree
tests =
  testGroup "LeiosFetch" $
    [ testProperty "the node's codec encodes each message as the CDDL specifies" $
        prop_nodeCodecMatchesCDDL
    | not isCDDLCDisabled
    ]
      <> [ testCase
             "the minimal transaction is minLeiosTxBytesSize bytes, and the ledger decodes it"
             test_minimalDijkstraTx
         ]

-- | 'minLeiosTxBytesSize' and its derivation hold: the transaction the
-- derivation counts is exactly that many bytes, and the ledger accepts it.
-- An era that shrinks the minimal transaction must fail this test and revisit
-- the constant, which a smaller minimum would make reject valid transactions.
--
-- The test decodes handwritten bytes rather than encoding a ledger-built
-- transaction, because the bound is on what decoders accept, which is wider
-- than what the ledger's encoder emits: since Conway the encoder writes the
-- input set behind the three-byte tag 258, so its smallest transaction takes
-- 50 bytes, while the decoder also accepts the untagged set -- and a
-- transaction's bytes are its submitter's, preserved from the mempool into
-- the endorser blocks that reference them.
test_minimalDijkstraTx :: Assertion
test_minimalDijkstraTx = do
  BS.length minimalDijkstraTx @?= fromIntegral minLeiosTxBytesSize
  case decodeFullAnnotator
         (eraProtVerLow @DijkstraEra)
         (T.pack "Tx")
         decCBOR
         (fromStrict minimalDijkstraTx) ::
         Either DecoderError (Tx TopTx DijkstraEra) of
    Left err -> assertFailure $ "the ledger rejects the minimal transaction: " <> show err
    Right _tx -> pure ()

-- | The derivation of 'minLeiosTxBytesSize', as encoding terms: the smallest
-- @block_transaction@ the Dijkstra CDDL admits around the one input the
-- ledger requires. It composes top-down:
--
-- > block_transaction =
-- >   [transaction_body, transaction_witness_set, auxiliary_data/ nil, bool]
-- >
-- >   array(4) head                                            1
-- >   transaction_body                                        43
-- >   transaction_witness_set: all entries optional, so {}     1
-- >   auxiliary_data/ nil: nil                                 1
-- >   bool: the is_valid flag                                  1
-- >                                                      -- = 47
--
-- > transaction_body =
-- >   { 0 : set<transaction_input>, 1 : [* transaction_output], 2 : coin, ?.. }
-- >
-- >   map(3) head: only the three required entries             1
-- >   0: key, the untagged set's array(1) head, one input  2 + 36
-- >   1: key, an empty output list                             2
-- >   2: key, a one-byte coin                                  2
-- >                                                      -- = 43
--
-- > transaction_input = [transaction_id : transaction_id, index : uint .size 2]
-- >
-- >   array(2) head                                            1
-- >   transaction_id: a 32-byte hash behind a 2-byte head     34
-- >   index: one byte                                          1
-- >                                                      -- = 36
--
-- That one input is the ledger's doing, not the grammar's: the UTXO rule
-- rejects an empty input set (@InputSetEmptyUTxO@), which lifts the floor
-- from the grammar's 11 bytes to 47. Everything validity otherwise
-- requires -- witnesses, the minimum fee's full coin -- only adds bytes, so
-- 47 bounds valid transactions from below, though not tightly. The count
-- takes the minimal encoding at each choice the grammar leaves open: the
-- untagged set alternative and minimal definite-length heads.
minimalDijkstraTx :: BS.ByteString
minimalDijkstraTx =
  CBOR.toStrictByteString $
    CBOR.encodeListLen 4 -- block_transaction
      <> CBOR.encodeMapLen 3 -- transaction_body: the three required entries
      <> CBOR.encodeWord 0 -- inputs
      <> CBOR.encodeListLen 1 -- the untagged set, one input
      <> CBOR.encodeListLen 2 -- transaction_input
      <> CBOR.encodeBytes (BS.replicate 32 0) -- the transaction id
      <> CBOR.encodeWord 0 -- the index
      <> CBOR.encodeWord 1 -- outputs
      <> CBOR.encodeListLen 0 -- none
      <> CBOR.encodeWord 2 -- fee
      <> CBOR.encodeWord 0 -- a one-byte coin
      <> CBOR.encodeMapLen 0 -- transaction_witness_set
      <> CBOR.encodeNull -- auxiliary_data/ nil
      <> CBOR.encodeBool True -- the is_valid flag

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
