{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests for the on-disk serialisation of Peras certificate files.
module Test.Ouroboros.Storage.PerasCertDB.Serialisation (tests) where

import Cardano.Binary (serialize)
import Control.Monad (void)
import Control.Tracer (Tracer, mkTracer)
import Data.Bits (xor)
import qualified Data.ByteString.Lazy as BSL
import Data.IORef
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isNothing)
import qualified Data.Set.NonEmpty as NESet
import Data.Word (Word8)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( RelativeTime (..)
  , WithArrivalTime (..)
  )
import Ouroboros.Consensus.Peras.Cert.Mock (MockPerasCert (..))
import qualified Ouroboros.Consensus.Storage.PerasCertDB as PerasCertDB
import System.FS.API.Lazy
import qualified System.FS.Sim.MockFS as MockFS
import System.FS.Sim.STM (simHasFS')
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)
import Test.Util.Peras.Mock (genMockPerasCert, genMockPerasVotingCommittee)
import Test.Util.TestBlock (CodecConfig (TestBlockCodecConfig), TestBlock)

tests :: TestTree
tests =
  testGroup
    "Serialisation"
    [ testProperty "roundtrip" prop_roundtrip
    , testProperty "unknown version" prop_unknownVersion
    , testProperty "empty, zeroed or truncated file" prop_malformed
    , testProperty "corrupt payload" prop_corruptPayload
    , testGroup "discarding files on opening the database" discardOnOpenTests
    , testCase "golden bytes of the current version" test_golden
    ]

-- | The certificate type stored by the 'PerasCertDB'.
type Cert = WithArrivalTime (ValidatedPerasCert TestBlock)

genCert :: Gen Cert
genCert = do
  committee <- genMockPerasVotingCommittee
  cert <- genMockPerasCert committee
  arrivalTime <- RelativeTime . fromIntegral <$> arbitrary @Word
  pure $
    WithArrivalTime arrivalTime $
      ValidatedPerasCert cert (perasWeight (defaultPerasParams @TestBlock))

genRoundNo :: Gen PerasRoundNo
genRoundNo = PerasRoundNo <$> arbitrary

certRound :: Cert -> PerasRoundNo
certRound (WithArrivalTime _ vpc) = getPerasCertRound (vpcCert vpc)

serialiseCert :: PerasCertDB.CertFileVersion -> Cert -> BSL.ByteString
serialiseCert = PerasCertDB.serialiseCertFile TestBlockCodecConfig

deserialiseCert :: PerasRoundNo -> BSL.ByteString -> Either PerasCertDB.CertFileError Cert
deserialiseCert roundNo = PerasCertDB.deserialiseCertFile TestBlockCodecConfig roundNo

genKnownVersion :: Gen PerasCertDB.CertFileVersion
genKnownVersion = elements [minBound .. maxBound]

genUnknownVersion :: Gen Word8
genUnknownVersion = chooseBoundedIntegral (1, maxBound) `suchThat` unknownVersion
 where
  unknownVersion = isNothing . PerasCertDB.certFileVersionFromNumber

-- | A file of the given version with an arbitrary payload, which passes the
-- integrity check of that version.
fileWithPayload :: PerasCertDB.CertFileVersion -> BSL.ByteString -> BSL.ByteString
fileWithPayload = PerasCertDB.frameCertFile

-- | Convenient predicates for the tests.
isMalformed
  , isChecksumMismatch
  , isUnknownVersion
  , isUndecodable
  , isRoundMismatch ::
    PerasCertDB.CertFileError -> Bool
isMalformed = \case PerasCertDB.CertFileMalformed{} -> True; _ -> False
isChecksumMismatch = \case PerasCertDB.CertFileChecksumMismatch{} -> True; _ -> False
isUnknownVersion = \case PerasCertDB.CertFileUnknownVersion{} -> True; _ -> False
isUndecodable = \case PerasCertDB.CertFileUndecodable{} -> True; _ -> False
isRoundMismatch = \case PerasCertDB.CertFileRoundMismatch{} -> True; _ -> False

-- | The integrity check fails with an error satisfying the predicate.
failsWith ::
  Either PerasCertDB.CertFileError a ->
  (PerasCertDB.CertFileError -> Bool) ->
  Property
failsWith r p = case r of
  Left err -> counterexample (show err) (p err)
  Right _ -> counterexample "integrity check passed" False

-- | Every known version can be serialised and then deserialised
-- to the original value.
prop_roundtrip :: Property
prop_roundtrip = forAll genCert $ \cert ->
  forAll genKnownVersion $ \version ->
    let roundNo = certRound cert
     in case deserialiseCert roundNo (serialiseCert version cert) of
          Left err -> counterexample (show err) False
          Right cert' -> cert' === cert

-- | Deserialising any certificate file bytes with an unknown (but allowed)
-- version number fails as such. This is the first check on any file format,
-- so the bytes after the version are irrelevant.
prop_unknownVersion :: Property
prop_unknownVersion = forAll genRoundNo $ \roundNo ->
  forAll genUnknownVersion $ \version ->
    forAll arbitrary $ \rest ->
      deserialiseCert roundNo (serialize version <> BSL.pack rest)
        `failsWith` isUnknownVersion

-- | Empty, zeroed and truncated files are corrupt, rather than of an unknown
-- version.
prop_malformed :: Property
prop_malformed = forAll genCert $ \cert ->
  forAll genKnownVersion $ \version ->
    forAll (choose (1, 64)) $ \zeroes ->
      let roundNo = certRound cert
          file = serialiseCert version cert
       in forAll (choose (0, BSL.length file - 1)) $ \len ->
            conjoin
              [ deserialiseCert roundNo BSL.empty `failsWith` isMalformed
              , deserialiseCert roundNo (BSL.replicate zeroes 0) `failsWith` isMalformed
              , deserialiseCert roundNo (BSL.take len file)
                  -- After truncation, the version number might still be parsed,
                  -- resulting in a checksum mismatch.
                  `failsWith` (\e -> isMalformed e || isChecksumMismatch e)
              ]

-- | Corrupting the end of the file (i.e. of the payload) is detected.
prop_corruptPayload :: Property
prop_corruptPayload = forAll genCert $ \cert ->
  forAll genKnownVersion $ \version ->
    forAll (choose (1, 4)) $ \fromEnd ->
      forAll (choose (1, maxBound)) $ \bitFlipMask ->
        deserialiseCert
          (certRound cert)
          (corruptByteFromEnd fromEnd bitFlipMask (serialiseCert version cert))
          `failsWith` isChecksumMismatch

corruptByteFromEnd :: Int -> Word8 -> BSL.ByteString -> BSL.ByteString
corruptByteFromEnd fromEnd bitFlipMask file =
  prefix <> BSL.map (xor bitFlipMask) (BSL.take 1 suffix) <> BSL.drop 1 suffix
 where
  (prefix, suffix) = BSL.splitAt (BSL.length file - fromIntegral fromEnd) file

-- | A file that cannot be loaded is kept or removed, depending on the error.
discardOnOpenTests :: [TestTree]
discardOnOpenTests =
  [ testProperty "unknown version is kept" $
      withValidFile $ \roundNo file ->
        forAll genUnknownVersion $ \unknownVersion ->
          discardsOnOpen PerasCertDB.KeepCertFile isUnknownVersion roundNo (serialize unknownVersion <> file)
  , testProperty "undecodable is kept" $
      forAll genRoundNo $ \roundNo ->
        forAll genKnownVersion $ \version ->
          -- The @0xff@ byte is not a valid CBOR header, so the payload cannot be decoded.
          discardsOnOpen
            PerasCertDB.KeepCertFile
            isUndecodable
            roundNo
            (fileWithPayload version (BSL.pack [0xff]))
  , testProperty "zeroed is removed" $
      once $
        discardsOnOpen PerasCertDB.RemoveCertFile isMalformed (PerasRoundNo 0) (BSL.replicate 32 0)
  , testProperty "empty is removed" $
      once $
        discardsOnOpen PerasCertDB.RemoveCertFile isMalformed (PerasRoundNo 0) BSL.empty
  , testProperty "checksum mismatch is removed" $
      withValidFile $ \roundNo file ->
        discardsOnOpen PerasCertDB.RemoveCertFile isChecksumMismatch roundNo (corruptByteFromEnd 1 1 file)
  , testProperty "round mismatch is removed" $
      withValidFile $ \roundNo file ->
        discardsOnOpen
          PerasCertDB.RemoveCertFile
          isRoundMismatch
          (PerasRoundNo (unPerasRoundNo roundNo + 1))
          file
  ]

-- | A valid file of an arbitrary certificate in a known version, along with the
-- round of that certificate.
withValidFile :: (PerasRoundNo -> BSL.ByteString -> Property) -> Property
withValidFile k = forAll genCert $ \cert ->
  forAll genKnownVersion $ \version ->
    k (certRound cert) (serialiseCert version cert)

-- | Opening a database over a directory containing only the given file
-- discards that file. The property holds iff exactly one
-- 'PerasCertDB.DiscardCertFile' event is traced, which is a
-- 'PerasCertDB.DiscardCert' whose error satisfies the predicate and whose action
-- is the expected one, and the file is still on disk iff that action is
-- 'PerasCertDB.KeepCertFile'.
--
-- Any other outcome fails the property: the file being loaded (no event), an
-- error not satisfying the predicate, a different action, failing to take the
-- action ('PerasCertDB.FailedReadFailureAction'), or more than one event.
discardsOnOpen ::
  -- | Action the database must decide on (and take) for the file.
  PerasCertDB.ReadFailureAction ->
  -- | Predicate the error reported for the file must satisfy.
  (PerasCertDB.CertFileError -> Bool) ->
  -- | Round the file is named after (see 'PerasCertDB.certFilePath'), which
  -- need not be the round of the certificate it contains.
  PerasRoundNo ->
  -- | Contents of the file.
  BSL.ByteString ->
  Property
discardsOnOpen action p fileRound bytes = ioProperty $ do
  (events, fileRemains) <- openWithSingleFile fileRound bytes
  pure $ case events of
    [PerasCertDB.DiscardCert err action']
      | p err ->
          action'
            === action
            .&&. fileRemains
            === (action == PerasCertDB.KeepCertFile)
    _ -> counterexample (show events) False

-- | Open a database over a directory with a single file, and return the
-- 'PerasCertDB.DiscardCertFile' events and whether the file is still there.
openWithSingleFile ::
  PerasRoundNo -> BSL.ByteString -> IO ([PerasCertDB.DiscardCertFileEvent], Bool)
openWithSingleFile fileRound bytes = do
  hasFS <- simHasFS' MockFS.empty
  withFile hasFS (PerasCertDB.certFilePath fileRound) (WriteMode MustBeNew) $ \h ->
    void $ hPutAll hasFS h bytes
  events <- newIORef []
  let tracer :: Tracer IO (PerasCertDB.TraceEvent TestBlock)
      tracer = mkTracer $ \case
        PerasCertDB.DiscardCertFile e -> modifyIORef events (e :)
        _ -> pure ()
  _ <-
    PerasCertDB.createDB @IO @TestBlock $
      PerasCertDB.PerasCertDbArgs tracer TestBlockCodecConfig (SomeHasFS hasFS)
  (,) <$> readIORef events <*> (not . null <$> listDirectory hasFS (mkFsPath []))

-- | The exact bytes written for a fixed certificate. Any change to them
-- requires a new 'PerasCertDB.CertFileVersion' (see its documentation), with
-- this test keeping the bytes of the current version.
test_golden :: Assertion
test_golden =
  assertEqual
    "serialised certificate file"
    expected
    (BSL.unpack $ serialiseCert PerasCertDB.currentCertFileVersion cert)
 where
  cert =
    WithArrivalTime (RelativeTime 42) $
      ValidatedPerasCert
        MockPerasCert
          { mockCertRound = PerasRoundNo 5
          , mockCertBlock = GenesisPoint
          , mockCertVoters = NESet.fromList (PerasSeatIndex 1 NE.:| [PerasSeatIndex 3])
          }
        (PerasWeight 1)
  expected =
    [ 0x01 -- version
    , 0x1a -- start CRC32 checksum => CBOR header: 4-byte unsigned integer
    , 0x47
    , 0x92
    , 0x0e
    , 0x62 -- end CRC32 checksum
    , 0x83 -- start payload => CBOR array of 3 items: [arrivalTime, boost, cert]
    , 0x1b -- start arrival time => CBOR header: 8-byte unsigned integer
    , 0x00
    , 0x00
    , 0x26
    , 0x32
    , 0xe3
    , 0x14
    , 0xa0
    , 0x00 -- end arrival time
    , 0x01 -- boost
    , 0x83 -- start cert => CBOR array of 3 items: [round, point, voters]
    , 0x05 -- round
    , 0x80 -- point: genesis
    , 0x9f -- start voters array => CBOR indefinite-length array
    , 0x01
    , 0x03
    , 0xff -- end voters array, end cert
    ]
