{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests of the on-disk format of the PerasCertDB certificate files, i.e.
-- their integrity checks, and what is done with the files that fail them.
module Test.Ouroboros.Storage.PerasCertDB.FileFormat (tests) where

import Cardano.Binary (ToCBOR (..), serialize)
import qualified Codec.Serialise as Serialise
import Control.Monad (void)
import Control.Tracer (Tracer, mkTracer)
import Data.Bits (xor)
import qualified Data.ByteString.Lazy as BSL
import Data.IORef
import qualified Data.List.NonEmpty as NE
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
import System.FS.CRC (CRC (..), computeCRC)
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
    "FileFormat"
    [ testProperty "roundtrip" prop_roundtrip
    , testProperty "unknown version" prop_unknownVersion
    , testProperty "empty, zeroed or truncated file" prop_malformed
    , testProperty "corrupt payload" prop_corruptPayload
    , testProperty "handling of files that cannot be loaded" prop_handling
    , testCase "golden bytes of the current version" test_golden
    ]

type Cert = WithArrivalTime (ValidatedPerasCert TestBlock)

genCert :: Gen Cert
genCert = do
  committee <- genMockPerasVotingCommittee
  cert <- genMockPerasCert committee
  arrivalTime <- RelativeTime . fromIntegral <$> arbitrary @Word
  pure $
    WithArrivalTime arrivalTime $
      ValidatedPerasCert cert (perasWeight (defaultPerasParams @TestBlock))

certRound :: Cert -> PerasRoundNo
certRound (WithArrivalTime _ vpc) = getPerasCertRound (vpcCert vpc)

serialiseCert :: Cert -> BSL.ByteString
serialiseCert = PerasCertDB.serialiseCertFile TestBlockCodecConfig

currentVersionBytes :: BSL.ByteString
currentVersionBytes =
  Serialise.serialise $
    PerasCertDB.certFileVersionNumber PerasCertDB.currentCertFileVersion

-- | A file of the current version with an arbitrary payload, and a valid
-- checksum.
fileWithPayload :: BSL.ByteString -> BSL.ByteString
fileWithPayload payload = currentVersionBytes <> crc <> payload
 where
  crc = serialize $ toCBOR (getCRC (computeCRC (currentVersionBytes <> payload)))

integrityCheck ::
  PerasRoundNo ->
  BSL.ByteString ->
  Either PerasCertDB.CertFileError PerasCertDB.CertFilePayload
integrityCheck = PerasCertDB.certFileBytesIntegrityCheck

isMalformed, isChecksumMismatch, isUnknownVersion :: PerasCertDB.CertFileError -> Bool
isMalformed = \case PerasCertDB.CertFileMalformed{} -> True; _ -> False
isChecksumMismatch = \case PerasCertDB.CertFileChecksumMismatch{} -> True; _ -> False
isUnknownVersion = \case PerasCertDB.CertFileUnknownVersion{} -> True; _ -> False

isUndecodable, isRoundMismatch :: PerasCertDB.CertFileError -> Bool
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

prop_roundtrip :: Property
prop_roundtrip = forAll genCert $ \cert ->
  let roundNo = certRound cert
   in case integrityCheck roundNo (serialiseCert cert) of
        Left err -> counterexample (show err) False
        Right payload ->
          PerasCertDB.deserialiseCertPayload TestBlockCodecConfig roundNo payload
            === Right cert

prop_unknownVersion :: Property
prop_unknownVersion = forAll genCert $ \cert ->
  forAll (choose (1, maxBound)) $ \(version :: Word8) ->
    forAll arbitrary $ \rest ->
      let versionBytes = Serialise.serialise version
       in versionBytes /= currentVersionBytes ==>
            integrityCheck (certRound cert) (versionBytes <> BSL.pack rest)
              `failsWith` isUnknownVersion

-- | Empty, zeroed and truncated files are corrupt, rather than of an unknown
-- version.
prop_malformed :: Property
prop_malformed = forAll genCert $ \cert ->
  forAll (choose (1, 64)) $ \zeroes ->
    let roundNo = certRound cert
        file = serialiseCert cert
     in forAll (choose (0, BSL.length file - 1)) $ \len ->
          conjoin
            [ integrityCheck roundNo BSL.empty `failsWith` isMalformed
            , integrityCheck roundNo (BSL.replicate zeroes 0) `failsWith` isMalformed
            , integrityCheck roundNo (BSL.take len file)
                `failsWith` (\e -> isMalformed e || isChecksumMismatch e)
            ]

-- | Corrupting the end of the file (i.e. of the payload) is detected.
prop_corruptPayload :: Property
prop_corruptPayload = forAll genCert $ \cert ->
  forAll (choose (1, 4)) $ \fromEnd ->
    forAll (choose (1, maxBound)) $ \mask ->
      integrityCheck (certRound cert) (corruptByteFromEnd fromEnd mask (serialiseCert cert))
        `failsWith` isChecksumMismatch

corruptByteFromEnd :: Int -> Word8 -> BSL.ByteString -> BSL.ByteString
corruptByteFromEnd fromEnd mask file = prefix <> BSL.map (xor mask) (BSL.take 1 suffix) <> BSL.drop 1 suffix
 where
  (prefix, suffix) = BSL.splitAt (BSL.length file - fromIntegral fromEnd) file

-- | Open a database over a directory with a single file, and return the
-- 'PerasCertDB.DiscardCertFile' events and whether the file is still there.
openWithFile :: PerasRoundNo -> BSL.ByteString -> IO ([PerasCertDB.DiscardCertFileEvent], Bool)
openWithFile fileRound bytes = do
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

-- | A file that cannot be loaded is kept or removed, depending on the error.
prop_handling :: Property
prop_handling = forAll genCert $ \cert -> ioProperty $ do
  let roundNo = certRound cert
      otherRound = PerasRoundNo (unPerasRoundNo roundNo + 1)
      valid = serialiseCert cert
  conjoin
    <$> mapM
      (\(name, fileRound, bytes, p, action) -> expect name fileRound bytes p action)
      [
        ( "unknown version"
        , roundNo
        , Serialise.serialise (200 :: Word8) <> valid
        , isUnknownVersion
        , PerasCertDB.KeepCertFile
        )
      , ("undecodable", roundNo, fileWithPayload (BSL.pack [0xff]), isUndecodable, PerasCertDB.KeepCertFile)
      , ("zeroed", roundNo, BSL.replicate 32 0, isMalformed, PerasCertDB.RemoveCertFile)
      , ("empty", roundNo, BSL.empty, isMalformed, PerasCertDB.RemoveCertFile)
      ,
        ( "checksum mismatch"
        , roundNo
        , corruptByteFromEnd 1 1 valid
        , isChecksumMismatch
        , PerasCertDB.RemoveCertFile
        )
      , ("round mismatch", otherRound, valid, isRoundMismatch, PerasCertDB.RemoveCertFile)
      ]
 where
  expect name fileRound bytes p action = do
    (events, fileRemains) <- openWithFile fileRound bytes
    pure $
      counterexample name $
        case events of
          [PerasCertDB.DiscardCert err action']
            | p err ->
                action' === action
                  .&&. fileRemains === (action == PerasCertDB.KeepCertFile)
          _ -> counterexample (show events) False

-- | The exact bytes written for a fixed certificate. Any change to them
-- requires a new 'PerasCertDB.CertFileVersion' (see its documentation), with
-- this test keeping the bytes of the current version.
test_golden :: Assertion
test_golden =
  assertEqual "serialised certificate file" expected (BSL.unpack $ serialiseCert cert)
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
    , 0x1a
    , 0x47
    , 0x92
    , 0x0e
    , 0x62 -- checksum
    , 0x83 -- payload: [arrivalTime, boost, cert]
    , 0x1b
    , 0x00
    , 0x00
    , 0x26
    , 0x32
    , 0xe3
    , 0x14
    , 0xa0
    , 0x00 -- arrival time
    , 0x01 -- boost
    , 0x83
    , 0x05
    , 0x80
    , 0x9f
    , 0x01
    , 0x03
    , 0xff -- cert: [round, point, voters]
    ]
