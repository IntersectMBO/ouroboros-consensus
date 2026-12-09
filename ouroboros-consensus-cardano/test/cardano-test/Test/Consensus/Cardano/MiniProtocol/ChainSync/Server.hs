{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Checks 'inlineCertifiedEbTxs': what node-to-client ChainSync sends for one
-- block, and what a client decodes from it. Also checks
-- 'inlineCertifiedEbTxsFollower', which finds the endorser block each CertRB
-- certifies.
module Test.Consensus.Cardano.MiniProtocol.ChainSync.Server (tests) where

import qualified Cardano.Crypto.Hash as Hash
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import qualified Cardano.Ledger.BaseTypes as SL (ProtVer (..))
import Cardano.Ledger.Block (EbReferencesAnnouncement (..))
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Hashes (extractHash)
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Write as CBOR
import Control.Exception (throwIO, try)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as Lazy
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Cardano.Block
import Ouroboros.Consensus.Cardano.Node ()
import Ouroboros.Consensus.Leios.Types (LeiosPoint (..), LeiosTx (..), SerialisedEndorserBlock (..))
import Ouroboros.Consensus.MiniProtocol.ChainSync.Server
  ( CertRbWithoutEbTxs (..)
  , CertRbWithoutEbTxsReason (..)
  , inlineCertifiedEbTxs
  , inlineCertifiedEbTxsFollower
  )
import Ouroboros.Consensus.Node.NetworkProtocolVersion
import Ouroboros.Consensus.Node.Serialisation
import Ouroboros.Consensus.Shelley.HFEras (StandardDijkstraBlock)
import Ouroboros.Consensus.Shelley.Ledger
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Ouroboros.Consensus.Storage.ChainDB.API (Follower (..), WithPoint (..), withoutPoint)
import Ouroboros.Consensus.Storage.Serialisation (EncodeDisk (..))
import Ouroboros.Network.Block (ChainUpdate (..), Serialised (..))
import Test.Cardano.Ledger.Core.Arbitrary ()
import qualified Test.Consensus.Byron.Examples as Byron
import qualified Test.Consensus.Cardano.Examples as Cardano
import Test.Consensus.Cardano.SupportsLeios
  ( bodyHashMatches
  , firstExample
  , genCertRb
  , genEbTxs
  , genLeiosRb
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
    "node-to-client ChainSync server"
    [ tests_inlineCertifiedEbTxs
    , tests_inlineCertifiedEbTxsFollower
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
        "a CertRB with no known announcement throws NoAnnouncement"
        test_noAnnouncement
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
  expectReason isNoAnnouncement $
    send noResolver Nothing certRb (encode codecConfig certRb)

-- | A missing endorser block only drops the client: it is not reported as a
-- corrupt database.
test_ebNotFound :: IO ()
test_ebNotFound = do
  let certRb = fixed genDijkstraCertRb
  expectReason (== EbNotFound announcement) $
    send (resolveFrom []) (Just announcement) certRb (encode codecConfig certRb)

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
  The follower
-------------------------------------------------------------------------------}

tests_inlineCertifiedEbTxsFollower :: TestTree
tests_inlineCertifiedEbTxsFollower =
  testGroup "inlineCertifiedEbTxsFollower" $
    [ testCase "a CertRB after the block that announced its EB gets the EB's transactions" $
        follow [] [AddBlock announcer, AddBlock certRb]
          >>= (@?= [AddBlock (stored announcer), AddBlock (stored inlined)])
    , testCase "after a rollback, the announcement is read from the header at the rollback point" $
        follow [announcer] [RollBack (blockPoint announcer), AddBlock certRb]
          >>= (@?= [RollBack (blockPoint announcer), AddBlock (stored inlined)])
    , testCase "a CertRB that also announces an EB passes that EB on to the next CertRB" $
        follow [] [AddBlock announcer, AddBlock certRbAnnouncer, AddBlock certRb]
          >>= ( @?=
                  [ AddBlock (stored announcer)
                  , AddBlock (stored (inline eb certRbAnnouncer))
                  , AddBlock (stored (inline eb' certRb))
                  ]
              )
    ]
      <> [ testCase ("a CertRB " <> name <> " throws NoAnnouncement") $
             expectReason isNoAnnouncement (follow [] updates)
         | (name, updates) <-
             [ ("first in the chain", [AddBlock certRb])
             , ("after a block that announced nothing", [AddBlock announcer, AddBlock plain, AddBlock certRb])
             , ("after a rollback to genesis", [AddBlock announcer, RollBack GenesisPoint, AddBlock certRb])
             ]
         ]
      <> [ testCase "a CertRB after a rollback to a point whose header is not found throws NoHeaderAtRollback" $
             expectReason (== NoHeaderAtRollback) $
               follow [] [RollBack (blockPoint announcer), AddBlock certRb]
         , testCase "a block without a certificate after such a rollback is sent as stored" $
             follow [] [RollBack (blockPoint announcer), AddBlock plain]
               >>= (@?= [RollBack (blockPoint announcer), AddBlock (stored plain)])
         ]
 where
  ann = fixed arbitrary
  ann' = fixed (arbitrary `suchThat` (/= ann))
  announcer = fixed (dijkstraOnly (genLeiosRb False (SJust ann)))
  certRbAnnouncer = fixed (dijkstraOnly (genLeiosRb True (SJust ann')))
  plain = fixed (dijkstraOnly (genLeiosRb False SNothing))
  certRb = fixed genDijkstraCertRb
  ebTxs = fixed genEbTxs
  eb = serialisedEb ebTxs
  eb' = serialisedEb (fixed (genEbTxs `suchThat` ((/= map Core.txIdTx ebTxs) . map Core.txIdTx)))
  inline e = either (error . show) id . inlineEndorserBlockTxs e
  inlined = inline eb certRb
  stored = encode codecConfig

  -- The endorser block a block announced: at its slot, under the hash in its
  -- announcement.
  announcedBy a blk = MkLeiosPoint (blockSlot blk) (extractHash (ebReferencesAnnouncementHash a))

  -- 'eb' is announced by 'announcer', and 'eb'' by 'certRbAnnouncer'.
  resolveEb =
    resolveFrom [(announcedBy ann announcer, eb), (announcedBy ann' certRbAnnouncer, eb')]

  -- What 'inlineCertifiedEbTxsFollower' sends when its follower gives
  -- 'updates'. Headers for rollbacks are looked up in 'known'.
  follow known updates = do
    remaining <- newIORef updates
    let next = atomicModifyIORef' remaining $ \case
          [] -> ([], Nothing)
          u : us -> (us, Just (fmap (\b -> WithPoint (getHeader b, stored b) (blockPoint b)) u))
        flr =
          Follower
            { followerInstruction = next
            , followerInstructionBlocking =
                next >>= maybe (throwIO $ userError "no more updates") pure
            , followerForward = \_ -> pure Nothing
            , followerClose = pure ()
            }
        getHeaderAt rpt = pure $ getHeader <$> find ((== rpt) . blockRealPoint) known
    flr' <-
      inlineCertifiedEbTxsFollower blockConfig codecConfig resolveEb getHeaderAt flr
    let loop =
          followerInstruction flr' >>= \case
            Nothing -> pure []
            Just u -> (fmap withoutPoint u :) <$> loop
    loop

{-------------------------------------------------------------------------------
  Running the function
-------------------------------------------------------------------------------}

-- | What 'inlineCertifiedEbTxs' sends for this block, stored as these bytes.
send ::
  (LeiosPoint -> IO (Maybe SerialisedEndorserBlock)) ->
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

isNoAnnouncement :: CertRbWithoutEbTxsReason -> Bool
isNoAnnouncement = \case NoAnnouncement -> True; _ -> False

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
