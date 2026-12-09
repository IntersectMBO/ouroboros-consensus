{-# LANGUAGE TypeApplications #-}

-- | Measure certificate queries against real files and volatile snapshots.
module Bench.Storage (withStorageBenchmarks) where

import Control.Exception (evaluate)
import Control.Monad (forM_, join, unless)
import Control.Tracer (nullTracer)
import qualified Data.ByteString as BS
import Data.Functor.Identity (Identity)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import qualified Data.Set.NonEmpty as NESet
import Data.Word (Word64)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime (..), WithArrivalTime (..))
import Ouroboros.Consensus.Peras.Cert.Mock (MockPerasCert (..))
import Ouroboros.Consensus.Peras.Weight (perasWeightSnapshotToList)
import qualified Ouroboros.Consensus.Storage.PerasCertDB as CertDB
import Ouroboros.Consensus.Util.IOLike (atomically)
import Ouroboros.Consensus.Util.STM (forgetFingerprint)
import System.FS.API (SomeHasFS (..))
import System.FS.API.Types (MountPoint (..))
import System.FS.IO (ioHasFS)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty.Bench
import Test.Util.TestBlock (CodecConfig (TestBlockCodecConfig), TestBlock, TestHash (..))

-- Setup and writes are outside the measurements. The temporary directory is
-- cleaned up after tasty-bench finishes; the OS file cache is not cleared.
withStorageBenchmarks :: ([Benchmark] -> IO a) -> IO a
withStorageBenchmarks run = withSystemTempDirectory "peras-cert-db-bench" $ \dir -> do
  empty <- makeDB (dir </> "empty") 0
  small <- makeDB (dir </> "small") 64
  cached <- makeDB (dir </> "cached") 512
  historical <- makeDB (dir </> "historical") 512
  join $ atomically $ CertDB.garbageCollect historical (SlotNo maxBound)
  -- Check the fixture is useful before timing: these queries must load all
  -- requested certificates, including the ones evicted from memory.
  cachedCount <- queryCerts cached 128
  historicalCount <- queryCerts historical 128
  unless (cachedCount == 128 && historicalCount == 128) $
    fail "PerasCertDB benchmark fixture did not load the expected certificates"
  run
    [ bgroup
        "cert-db"
        [ bgroup
            "getCertsAfter"
            [ bgroup "cache" [benchQuery cached n | n <- [1, 16, 128]]
            , bgroup "historical" [benchQuery historical n | n <- [1, 16, 128]]
            ]
        , bgroup
            "raw-file-read"
            [ bench "1" $ nfIO $ BS.length <$> BS.readFile (dir </> "historical" </> "1.cert")
            , bench "16" $ nfIO $ sum <$> traverse (fmap BS.length . BS.readFile . certPath dir) [1 .. 16]
            ]
        , bgroup
            "getWeightSnapshot"
            [ bench "0" $ nfIO $ snapshotSize empty
            , bench "64" $ nfIO $ snapshotSize small
            , bench "512" $ nfIO $ snapshotSize cached
            ]
        ]
    ]
 where
  certPath dir r = dir </> "historical" </> show (r :: Int) <> ".cert"

makeDB :: FilePath -> Word64 -> IO (CertDB.PerasCertDB IO TestBlock)
makeDB path count = do
  let hasFS = ioHasFS (MountPoint path)
  db <-
    CertDB.createDB (CertDB.PerasCertDbArgs @Identity nullTracer TestBlockCodecConfig (SomeHasFS hasFS))
  forM_ [1 .. count] $ \r -> do
    result <- join $ atomically $ CertDB.addCert db (testCert r)
    unless (result == CertDB.AddedPerasCertToDB) $ fail "duplicate benchmark certificate"
  pure db

testCert :: Word64 -> WithArrivalTime (ValidatedPerasCert TestBlock)
testCert r =
  WithArrivalTime (RelativeTime 0) $
    ValidatedPerasCert
      { vpcCert =
          MockPerasCert
            (PerasRoundNo r)
            (BlockPoint (SlotNo r) (TestHash (r :| [])))
            (NESet.singleton (PerasSeatIndex 1))
      , vpcCertBoost = PerasWeight 1
      }

benchQuery :: CertDB.PerasCertDB IO TestBlock -> Word64 -> Benchmark
benchQuery db count = bench (show count) $ nfIO $ queryCerts db count

queryCerts :: CertDB.PerasCertDB IO TestBlock -> Word64 -> IO Int
queryCerts db count = do
  actions <- atomically $ CertDB.getCertsAfter db zeroPerasRoundNo count
  results <- traverse id actions
  evaluate $ length $ catMaybes $ Map.elems results

snapshotSize :: CertDB.PerasCertDB IO TestBlock -> IO Int
snapshotSize db = do
  snapshot <- atomically $ forgetFingerprint <$> CertDB.getWeightSnapshot db
  evaluate $ length $ perasWeightSnapshotToList snapshot
