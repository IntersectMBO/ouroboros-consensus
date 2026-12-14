{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Checks 'inlineCertifiedEbTxs': what node-to-client ChainSync sends for one
-- block, and what a client decodes from it.
module Test.Consensus.Cardano.MiniProtocol.ChainSync.Server (tests) where

import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import qualified Cardano.Ledger.BaseTypes as SL (ProtVer (..))
import Cardano.Ledger.Block (EbReferencesAnnouncement (..))
import qualified Cardano.Ledger.Block as SL
import Cardano.Ledger.Core (Tx, TxLevel (TopTx))
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Hashes (extractHash, originalBytes)
import qualified Cardano.Ledger.TxIn as SL (TxId)
import Cardano.Protocol.Leios.BlockHeader
  ( HeaderBody (..)
  , HeaderBodyRaw (..)
  , headerBody
  , headerSig
  , mkHeaderBody
  )
import qualified Cardano.Protocol.Leios.BlockHeader as Leios (Header (..))
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Write as CBOR
import Control.Exception (throwIO, try)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as Lazy
import Data.Foldable (toList)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Lens.Micro ((^.))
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
import Ouroboros.Consensus.Storage.Serialisation (EncodeDisk (..))
import Ouroboros.Network.Block (Serialised (..))
import Test.Cardano.Ledger.Core.Arbitrary ()
import Test.Cardano.Ledger.Dijkstra.Arbitrary
  ( genSmallDijkstraCertBlockBody
  , genSmallDijkstraTxsBlockBody
  )
import qualified Test.Consensus.Byron.Examples as Byron
import qualified Test.Consensus.Cardano.Examples as Cardano
import qualified Test.Consensus.Shelley.Examples as Shelley
import Test.QuickCheck
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)
import Test.Util.Serialisation.Examples (Examples (..))

tests :: TestTree
tests =
  testGroup
    "node-to-client ChainSync server"
    [ tests_inlineCertifiedEbTxs
    ]

tests_inlineCertifiedEbTxs :: TestTree
tests_inlineCertifiedEbTxs =
  testGroup
    "inlineCertifiedEbTxs"
    [ testCase
        "a block without a certificate is sent as stored, without decoding it"
        test_notCertRb
    , testCase
        "a CertRB is sent with the endorser block's transactions"
        test_certRb
    , testCase
        "a CertRB first in the chain throws NoAnnouncement"
        (test_noAnnouncement GenesisPoint)
    , testCase
        "a CertRB after a block that announced nothing throws NoAnnouncement"
        (test_noAnnouncement (blockPoint plain))
    , testCase
        "a CertRB after a block whose header is not found throws NoAnnouncement"
        (test_noAnnouncement (blockPoint certRbAnnouncer))
    , testCase
        "a CertRB whose endorser block is not stored throws EbNotFound"
        test_ebNotFound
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
-- its bytes need not even be a block, and nothing is looked up.
test_notCertRb :: IO ()
test_notCertRb = do
  let blk = firstExample Shelley.examplesDijkstra
  got <-
    inlineCertifiedEbTxs
      blockConfig
      codecConfig
      (\_ -> throwIO $ userError "a header was looked up")
      noResolver
      (blockPoint announcer)
      (blockPoint blk)
      (getHeader blk)
      notBytes
  got @?= notBytes

-- | What is sent is the CertRB with the transactions added by
-- 'inlineEndorserBlockTxs'. 'prop_clientDecodesCertRb' checks many CertRBs, so
-- one is enough here.
test_certRb :: IO ()
test_certRb = do
  let certRb = fixed genDijkstraCertRb
      eb = serialisedEb (fixed genEbTxs)
  expected <- either (assertFailure . show) pure (inlineEndorserBlockTxs eb certRb)
  got <- send (resolveTo eb) (blockPoint announcer) certRb (encode codecConfig certRb)
  got @?= encode codecConfig expected

-- | The block before the CertRB is given by its point.
test_noAnnouncement :: Point StandardDijkstraBlock -> IO ()
test_noAnnouncement prev = do
  let certRb = fixed genDijkstraCertRb
  expectReason (== NoAnnouncement) $
    send noResolver prev certRb (encode codecConfig certRb)

-- | A missing endorser block only drops the client: it is not reported as a
-- corrupt database.
test_ebNotFound :: IO ()
test_ebNotFound = do
  let certRb = fixed genDijkstraCertRb
  expectReason (== EbNotFound announcement) $
    send (resolveFrom []) (blockPoint announcer) certRb (encode codecConfig certRb)

test_undecodable :: IO ()
test_undecodable = do
  let certRb = fixed genDijkstraCertRb
  expectReason (\case Undecodable{} -> True; _ -> False) $
    send noResolver (blockPoint announcer) certRb notBytes

test_ebTxsNotInlined :: IO ()
test_ebTxsNotInlined = do
  let certRb = fixed genDijkstraCertRb
      eb = (serialisedEb []){serialisedTransactions = [MkLeiosTx (BS8.pack "not a tx")]}
  expectReason (\case EbTxsNotInlined{} -> True; _ -> False) $
    send (resolveTo eb) (blockPoint announcer) certRb (encode codecConfig certRb)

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
          (headersOf [BlockDijkstra announcer])
          (resolveTo (serialisedEb ebTxs))
          (blockPoint (BlockDijkstra announcer))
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

-- | What 'inlineCertifiedEbTxs' sends for this block, stored as these bytes,
-- after the block at the given point. Only the headers of 'announcer' and
-- 'plain' are found.
send ::
  (LeiosPoint -> IO (Maybe SerialisedEndorserBlock)) ->
  Point StandardDijkstraBlock ->
  StandardDijkstraBlock ->
  Serialised StandardDijkstraBlock ->
  IO (Serialised StandardDijkstraBlock)
send resolveEb prev blk =
  inlineCertifiedEbTxs
    blockConfig
    codecConfig
    (headersOf [announcer, plain])
    resolveEb
    prev
    (blockPoint blk)
    (getHeader blk)

-- | A header lookup that finds the headers of these blocks, and no others.
headersOf :: (GetHeader blk, HasHeader blk) => [blk] -> RealPoint blk -> IO (Maybe (Header blk))
headersOf blks rpt = pure $ getHeader <$> find ((== rpt) . blockRealPoint) blks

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

-- | A block that announces an endorser block, at 'announcement'.
announcer :: StandardDijkstraBlock
announcer = fixed (dijkstraOnly (genLeiosRb False (SJust announcerAnnouncement)))

-- | What 'announcer' announces.
announcerAnnouncement :: EbReferencesAnnouncement
announcerAnnouncement = fixed arbitrary

-- | A block that announces nothing.
plain :: StandardDijkstraBlock
plain = fixed (dijkstraOnly (genLeiosRb False SNothing))

-- | A CertRB that also announces an endorser block. Its header is never found.
certRbAnnouncer :: StandardDijkstraBlock
certRbAnnouncer = fixed (dijkstraOnly (genLeiosRb True (SJust (fixed arbitrary))))

-- | The endorser block 'announcer' announced: at its slot, under the hash in
-- its announcement.
announcement :: LeiosPoint
announcement =
  MkLeiosPoint
    (blockSlot announcer)
    (extractHash (ebReferencesAnnouncementHash announcerAnnouncement))

-- | A lookup that has this endorser block at 'announcement', and no other.
resolveTo :: SerialisedEndorserBlock -> LeiosPoint -> IO (Maybe SerialisedEndorserBlock)
resolveTo eb = resolveFrom [(announcement, eb)]

-- | A lookup that has these endorser blocks at these points, and no others.
resolveFrom ::
  [(LeiosPoint, SerialisedEndorserBlock)] -> LeiosPoint -> IO (Maybe SerialisedEndorserBlock)
resolveFrom ebs requested = pure $ lookup requested ebs

-- | A lookup the test does not expect to be called.
noResolver :: LeiosPoint -> IO (Maybe SerialisedEndorserBlock)
noResolver _ = throwIO $ userError "the lookup was called"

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
genDijkstraCertRb = dijkstraOnly genCertRb

dijkstraOnly :: Gen (CardanoBlock StandardCrypto) -> Gen StandardDijkstraBlock
dijkstraOnly gen =
  gen >>= \case
    BlockDijkstra blk -> pure blk
    _ -> error "dijkstraOnly: not a Dijkstra block"

-- | The block as the ChainDB stores it.
encode :: EncodeDisk blk blk => CodecConfig blk -> blk -> Serialised blk
encode ccfg = Serialised . CBOR.toLazyByteString . encodeDisk ccfg

-- | A CertRB in the form the node stores it: a certificate in its body and no
-- transactions.
genCertRb :: Gen (CardanoBlock StandardCrypto)
genCertRb = genLeiosRb True SNothing

-- | A Dijkstra block built on the example block's header, with the given
-- certificate flag and announcement. Its body holds a certificate if the flag
-- is set, and transactions otherwise.
genLeiosRb ::
  Bool ->
  StrictMaybe EbReferencesAnnouncement ->
  Gen (CardanoBlock StandardCrypto)
genLeiosRb containsCert ann = do
  body <-
    if containsCert
      then genSmallDijkstraCertBlockBody @DijkstraEra
      else genSmallDijkstraTxsBlockBody @DijkstraEra
  pure . BlockDijkstra . mkShelleyBlock $
    SL.Block (Leios.Header (hb' body) (headerSig hdr)) body
 where
  SL.Block hdr _ = shelleyBlockRaw (firstExample Shelley.examplesDijkstra)
  hb = headerBody hdr
  hb' body =
    mkHeaderBody (Proxy @DijkstraEra) $
      HeaderBodyRaw
        { hbrBlockNo = hbBlockNo hb
        , hbrSlotNo = hbSlotNo hb
        , hbrPrev = hbPrev hb
        , hbrVk = hbVk hb
        , hbrVrfVk = hbVrfVk hb
        , hbrVrfRes = hbVrfRes hb
        , hbrBodySize = hbBodySize hb
        , hbrBodyHash = Core.hashBlockBody body
        , hbrOCert = hbOCert hb
        , hbrVersionInfo = hbVersionInfo hb
        , hbrBlockBodyContainsLeiosCert = containsCert
        , hbrEbReferencesAnnouncement = ann
        }

-- | 1 to 5 small transactions, in order.
genEbTxs :: Gen [Tx TopTx DijkstraEra]
genEbTxs = do
  n <- choose (1, 5)
  (concat <$> vectorOf n (resize 5 genTxs)) `suchThat` (not . null)
 where
  genTxs = toList . (^. Core.txSeqBlockBodyL) <$> genSmallDijkstraTxsBlockBody @DijkstraEra

-- | An EB with these transactions, as the LeiosDB stores it.
-- 'inlineEndorserBlockTxs' reads only the transactions, so the endorsement is
-- left empty.
serialisedEb :: [Tx TopTx DijkstraEra] -> SerialisedEndorserBlock
serialisedEb txs =
  MkSerialisedEndorserBlock
    { serialisedEndorsement = Serialised mempty
    , serialisedTransactions = map (MkLeiosTx . originalBytes) txs
    }

-- | The transaction IDs in a Dijkstra block's body, in order.
txIdsOf :: CardanoBlock StandardCrypto -> [SL.TxId]
txIdsOf = \case
  BlockDijkstra blk ->
    let SL.Block _ body = shelleyBlockRaw blk
     in map Core.txIdTx (toList (body ^. Core.txSeqBlockBodyL))
  _ -> []

-- | Whether the body hash in the header matches the body.
bodyHashMatches :: CardanoBlock StandardCrypto -> Bool
bodyHashMatches = \case
  BlockDijkstra blk ->
    let SL.Block hdr body = shelleyBlockRaw blk
     in Core.hashBlockBody body == hbBodyHash (headerBody hdr)
  _ -> True

firstExample :: Examples blk -> blk
firstExample examples = case exampleBlock examples of
  (_, blk) : _ -> blk
  [] -> error "firstExample: no example block"
