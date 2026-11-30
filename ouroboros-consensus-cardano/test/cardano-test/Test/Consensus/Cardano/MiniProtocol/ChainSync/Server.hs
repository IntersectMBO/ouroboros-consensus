{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Checks 'inlineCertifiedEbTxs': what node-to-client ChainSync sends for one
-- block, and what a client decodes from it.
module Test.Consensus.Cardano.MiniProtocol.ChainSync.Server (tests) where

import qualified Cardano.Crypto.Hash as Hash
import qualified Cardano.Ledger.BaseTypes as SL (ProtVer (..))
import qualified Cardano.Ledger.Core as Core
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Write as CBOR
import Control.Exception (throwIO, try)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as Lazy
import qualified Data.Map.Strict as Map
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Cardano.Block
import Ouroboros.Consensus.Cardano.Node ()
import Ouroboros.Consensus.Leios.Types (LeiosPoint (..), LeiosTx (..), SerialisedEndorserBlock (..))
import Ouroboros.Consensus.MiniProtocol.ChainSync.Server
  ( CertRbWithoutEbTxs (..)
  , CertRbWithoutEbTxsReason (..)
  , inlineCertifiedEbTxs
  )
import Ouroboros.Consensus.Node.NetworkProtocolVersion
import Ouroboros.Consensus.Node.Serialisation
import Ouroboros.Consensus.Shelley.HFEras (StandardDijkstraBlock)
import Ouroboros.Consensus.Shelley.Ledger
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Ouroboros.Consensus.Storage.LedgerDB.Forker (ResolveEndorserBlock)
import Ouroboros.Consensus.Storage.Serialisation (EncodeDisk (..))
import Ouroboros.Network.Block (Serialised (..))
import qualified Test.Consensus.Byron.Examples as Byron
import qualified Test.Consensus.Cardano.Examples as Cardano
import Test.Consensus.Cardano.SupportsLeios
  ( bodyHashMatches
  , firstExample
  , genCertRb
  , genEbTxs
  , serialisedEb
  , txIdsOf
  )
import qualified Test.Consensus.Shelley.Examples as Shelley
import Test.QuickCheck
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "inlineCertifiedEbTxs"
    [ testCase
        "a block without a certificate is sent as stored, without decoding it"
        test_notCertRb
    , testCase
        "a CertRB is sent with the endorser block's transactions"
        test_certRb
    , testCase
        "a CertRB with no known announcement throws NoAnnouncement"
        test_noAnnouncement
    , testCase
        "a CertRB that does not decode throws Undecodable"
        test_undecodable
    , testCase
        "transactions that do not decode throw EbTxsNotInlined"
        test_ebTxsNotInlined
    , testProperty
        "a client decodes a CertRB with the endorser block's transactions, under the CertRB's hash"
        prop_clientDecodesCertRb
    ]

-- | The function only reads the header of a block without a certificate, so
-- its bytes need not even be a block, and the resolver is never called.
test_notCertRb :: IO ()
test_notCertRb = do
  let blk = firstExample Shelley.examplesDijkstra
  got <- send noResolver (Just announcement) blk notBytes
  got @?= notBytes

-- | What is sent is the CertRB with the transactions added by
-- 'inlineEndorserBlockTxs', which has its own property, so one CertRB is
-- enough.
test_certRb :: IO ()
test_certRb = do
  let certRb = fixed genDijkstraCertRb
      eb = serialisedEb (fixed genEbTxs)
  expected <- either (assertFailure . show) pure (inlineEndorserBlockTxs eb certRb)
  got <- send (resolveTo eb) (Just announcement) certRb (encode codecConfig certRb)
  got @?= encode codecConfig expected

test_noAnnouncement :: IO ()
test_noAnnouncement = do
  let certRb = fixed genDijkstraCertRb
  expectReason (\case NoAnnouncement -> True; _ -> False) $
    send noResolver Nothing certRb (encode codecConfig certRb)

test_undecodable :: IO ()
test_undecodable = do
  let certRb = fixed genDijkstraCertRb
  expectReason (\case Undecodable{} -> True; _ -> False) $
    send noResolver (Just announcement) certRb notBytes

test_ebTxsNotInlined :: IO ()
test_ebTxsNotInlined = do
  let certRb = fixed genDijkstraCertRb
      eb = (serialisedEb []){serialisedTransactions = [MkLeiosTx (BS8.pack "not a tx")]}
  expectReason (\case EbTxsNotInlined{} -> True; _ -> False) $
    send (resolveTo eb) (Just announcement) certRb (encode codecConfig certRb)

-- | What a client gets when the server sends it a CertRB: the same hash and
-- certificate as the stored CertRB, and the endorser block's transactions, in
-- order.
--
-- It checks every node-to-client version, because the server adds the
-- transactions whichever version the client negotiated.
--
-- The server leaves the header as it is. Clients must not run checks on a CertRB.
--
-- It runs 20 cases, because Dijkstra transactions are slow to generate.
prop_clientDecodesCertRb :: Property
prop_clientDecodesCertRb =
  withNumTests 20 . forAllShow genCertRb (show . blockPoint) $ \certRb ->
    forAllShow genEbTxs (show . map Core.txIdTx) $ \ebTxs -> ioProperty $ do
      -- The server sends the same bytes whichever version was negotiated.
      sent <-
        inlineCertifiedEbTxs
          cardanoBlockConfig
          Cardano.codecConfig
          (resolveTo (serialisedEb ebTxs))
          (Just announcement)
          (blockPoint certRb)
          (getHeader certRb)
          (encode Cardano.codecConfig certRb)
      pure $
        conjoin
          [ counterexample (show version) $ case decodeAsClient version sent of
              Left err -> counterexample err False
              Right got ->
                conjoin
                  [ counterexample "hash" $ blockHash got === blockHash certRb
                  , counterexample "certificate" $ blockLeiosCert got === blockLeiosCert certRb
                  , counterexample "transactions" $ txIdsOf got === map Core.txIdTx ebTxs
                  , counterexample "body hash of the stored CertRB" $ bodyHashMatches certRb
                  , counterexample "body hash of the CertRB sent" $ not (bodyHashMatches got)
                  , counterexample "blockMatchesHeader" . not $
                      blockMatchesHeader (getHeader got) got
                  ]
          | version <- Map.elems (supportedNodeToClientVersions (Proxy @(CardanoBlock StandardCrypto)))
          ]

-- | What a client decodes from a block the server sends.
decodeAsClient ::
  BlockNodeToClientVersion (CardanoBlock StandardCrypto) ->
  Serialised (CardanoBlock StandardCrypto) ->
  Either String (CardanoBlock StandardCrypto)
decodeAsClient version sent =
  case CBOR.deserialiseFromBytes (decodeNodeToClient Cardano.codecConfig version) bytes of
    Left err -> Left (show err)
    Right (rest, blk)
      | Lazy.null rest -> Right blk
      | otherwise -> Left "trailing bytes"
 where
  bytes = CBOR.toLazyByteString (encodeNodeToClient Cardano.codecConfig version sent)

{-------------------------------------------------------------------------------
  Running the function
-------------------------------------------------------------------------------}

-- | What 'inlineCertifiedEbTxs' sends for this block, stored as these bytes.
send ::
  ResolveEndorserBlock IO ->
  Maybe LeiosPoint ->
  StandardDijkstraBlock ->
  Serialised StandardDijkstraBlock ->
  IO (Serialised StandardDijkstraBlock)
send resolveEb mAnnounced blk =
  inlineCertifiedEbTxs
    blockConfig
    codecConfig
    resolveEb
    mAnnounced
    (blockPoint blk)
    (getHeader blk)

blockConfig :: BlockConfig StandardDijkstraBlock
blockConfig = shelleyBlockConfig @DijkstraEra

codecConfig :: CodecConfig StandardDijkstraBlock
codecConfig = ShelleyCodecConfig

-- | Only the Dijkstra config is used, as the function only reads a Dijkstra
-- block's header.
cardanoBlockConfig :: BlockConfig (CardanoBlock StandardCrypto)
cardanoBlockConfig =
  CardanoBlockConfig
    Byron.blockConfig
    (shelleyBlockConfig @ShelleyEra)
    (shelleyBlockConfig @AllegraEra)
    (shelleyBlockConfig @MaryEra)
    (shelleyBlockConfig @AlonzoEra)
    (shelleyBlockConfig @BabbageEra)
    (shelleyBlockConfig @ConwayEra)
    (shelleyBlockConfig @DijkstraEra)

shelleyBlockConfig ::
  forall era proto. ShelleyBasedEra era => BlockConfig (ShelleyBlock proto era)
shelleyBlockConfig =
  mkShelleyBlockConfig
    (SL.ProtVer (Core.eraProtVerLow @era) 0)
    Shelley.testShelleyGenesis
    []

-- | The endorser block the block before the CertRB announced.
announcement :: LeiosPoint
announcement = MkLeiosPoint (SlotNo 0) (Hash.castHash (Hash.hashWith (const mempty) ()))

-- | A resolver that has this endorser block at 'announcement', and no other.
resolveTo :: SerialisedEndorserBlock -> ResolveEndorserBlock IO
resolveTo eb point
  | point == announcement = pure eb
  | otherwise = throwIO $ userError "resolved the wrong endorser block"

-- | A resolver the test does not expect to be called.
noResolver :: ResolveEndorserBlock IO
noResolver _ = throwIO $ userError "the resolver was called"

-- | Bytes that are not a block.
notBytes :: Serialised StandardDijkstraBlock
notBytes = Serialised (Lazy.fromStrict (BS8.pack "not a block"))

-- | That the action throws 'CertRbWithoutEbTxs' with a reason the predicate
-- accepts.
expectReason :: (CertRbWithoutEbTxsReason -> Bool) -> IO a -> IO ()
expectReason isExpected action =
  try @(CertRbWithoutEbTxs StandardDijkstraBlock) action >>= \case
    Left e
      | isExpected (certRbReason e) -> pure ()
      | otherwise -> assertFailure $ "unexpected reason: " <> show (certRbReason e)
    Right _ -> assertFailure "expected CertRbWithoutEbTxs"

{-------------------------------------------------------------------------------
  Helpers
-------------------------------------------------------------------------------}

-- | A value from the generator, the same on every run, so a failure can be
-- reproduced.
fixed :: Gen a -> a
fixed gen = unGen gen (mkQCGen 0) 30

genDijkstraCertRb :: Gen StandardDijkstraBlock
genDijkstraCertRb =
  genCertRb >>= \case
    BlockDijkstra blk -> pure blk
    _ -> error "genCertRb: not a Dijkstra block"

-- | The block as the ChainDB stores it.
encode :: EncodeDisk blk blk => CodecConfig blk -> blk -> Serialised blk
encode ccfg = Serialised . CBOR.toLazyByteString . encodeDisk ccfg
