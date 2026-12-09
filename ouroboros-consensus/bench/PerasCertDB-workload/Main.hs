{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TypeApplications #-}

-- | A repeatable retention workload. Each run is a separate process so live
-- heap measurements are not contaminated by another scenario's database.
module Main (main) where

import Control.Monad (foldM, forM_, join, unless, when)
import Control.Tracer (mkTracer)
import Data.Functor.Identity (Identity)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set.NonEmpty as NESet
import Data.Word (Word64)
import GHC.Stats (GCDetails (gcdetails_live_bytes), RTSStats (gc), getRTSStats, getRTSStatsEnabled)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime (..), WithArrivalTime (..))
import Ouroboros.Consensus.Peras.Cert.Mock (MockPerasCert (..))
import qualified Ouroboros.Consensus.Storage.PerasCertDB as CertDB
import Ouroboros.Consensus.Util.IOLike (atomically)
import qualified System.Directory as Directory
import System.Environment (getArgs)
import System.FS.API (HasFS (..), SomeHasFS (..), mkFsPath)
import System.FS.API.Lazy (OpenMode (ReadMode))
import System.FS.API.Types (MountPoint (..))
import System.FS.IO (ioHasFS)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (WriteMode), hFlush, hPutStrLn, withFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (performMajorGC)
import Test.Util.TestBlock (CodecConfig (TestBlockCodecConfig), TestBlock, TestHash (..))
import Text.Read (readMaybe)

data Scenario = Healthy | TemporaryFailure | PersistentFailure
  deriving (Eq, Show)

main :: IO ()
main = do
  args <- getArgs
  (scenario, output, rounds, window, sampleEvery, gcEvery) <- case args of
    [name, path] -> (,,,,,) <$> parseScenario name <*> pure path <*> pure 1500 <*> pure 128 <*> pure 50 <*> pure 25
    [name, path, n, w, s, g] ->
      (,,,,,)
        <$> parseScenario name
        <*> pure path
        <*> positive "rounds" n
        <*> positive "window" w
        <*> positive "sample-every" s
        <*> positive "gc-every" g
    _ ->
      fail
        "usage: PerasCertDB-workload (healthy|temporary|persistent) OUTPUT.csv [ROUNDS WINDOW SAMPLE_EVERY GC_EVERY] +RTS -T -RTS"
  enabled <- getRTSStatsEnabled
  unless enabled $ fail "RTS statistics are required: run with +RTS -T -RTS"
  withSystemTempDirectory "peras-cert-workload" $ \dir ->
    withFile output WriteMode $ \csv -> do
      failing <- newIORef False
      readCount <- newIORef (0 :: Int)
      stored <- newIORef (0 :: Int)
      failedWrites <- newIORef (0 :: Int)
      let rawFS = ioHasFS (MountPoint dir)
          fs =
            rawFS
              { hOpen = \path mode -> do
                  case mode of
                    ReadMode -> modifyIORef' readCount (+ 1)
                    _ -> pure ()
                  hOpen rawFS path mode
              , hPutSome = \h bytes -> do
                  shouldFail <- readIORef failing
                  if shouldFail
                    then removeFile rawFS (mkFsPath ["injected-write-failure"]) >> pure 0
                    else hPutSome rawFS h bytes
              }
          tracer = mkTracer $ \event -> case event of
            CertDB.StoreCertFile (CertDB.StoredCertFile _) -> modifyIORef' stored (+ 1)
            CertDB.StoreCertFile (CertDB.FailedToStoreCertFile _ _) -> modifyIORef' failedWrites (+ 1)
            _ -> pure ()
      db <- CertDB.createDB (CertDB.PerasCertDbArgs @Identity tracer TestBlockCodecConfig (SomeHasFS fs))
      hPutStrLn
        csv
        "scenario,round,live_heap_bytes,volatile_certs,pending_certs,historical_rounds,files,logical_file_bytes,failed_write_attempts"
      sample csv scenario dir db readCount stored failedWrites 0 0
      cutoff <- newIORef 0
      forM_ [1 .. rounds] $ \r -> do
        writeIORef failing (failureAt scenario rounds r)
        result <- join $ atomically $ CertDB.addCert db (testCert r)
        unless (result == CertDB.AddedPerasCertToDB) $ fail "duplicate round in workload"
        when (r `mod` gcEvery == 0 || r == rounds) $ do
          let boundary = if r > window then r - window + 1 else 0
          writeIORef cutoff boundary
          join $ atomically $ CertDB.garbageCollect db (SlotNo boundary)
        when (r `mod` sampleEvery == 0 || r == rounds) $ do
          boundary <- readIORef cutoff
          sample csv scenario dir db readCount stored failedWrites r boundary
      hFlush csv
 where
  positive label s = case readMaybe s of
    Just n | n > 0 -> pure n
    _ -> fail (label <> " must be a positive integer")
  parseScenario "healthy" = pure Healthy
  parseScenario "temporary" = pure TemporaryFailure
  parseScenario "persistent" = pure PersistentFailure
  parseScenario _ = fail "scenario must be healthy, temporary, or persistent"

failureAt :: Scenario -> Word64 -> Word64 -> Bool
failureAt Healthy _ _ = False
failureAt TemporaryFailure total r = r > total `div` 3 && r <= 2 * total `div` 3
failureAt PersistentFailure total r = r > total `div` 3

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

-- Measure live heap before constructing the probe. Then check every advertised
-- cert, identifying in-memory reads by whether they open a file. Since slots
-- equal rounds, the last GC boundary distinguishes volatile from pending.
sample ::
  Handle ->
  Scenario ->
  FilePath ->
  CertDB.PerasCertDB IO TestBlock ->
  IORef Int ->
  IORef Int ->
  IORef Int ->
  Word64 ->
  Word64 ->
  IO ()
sample csv scenario dir db readCount stored failedWrites roundNo boundary = do
  performMajorGC
  live <- gcdetails_live_bytes . gc <$> getRTSStats
  actions <- atomically $ CertDB.getCertsAfter db zeroPerasRoundNo maxBound
  unless (Map.size actions == fromIntegral roundNo) $ fail "a certificate disappeared from the index"
  (!volatile, !pending) <- foldM classify (0 :: Int, 0 :: Int) (Map.toAscList actions)
  historical <- readIORef stored
  failures <- readIORef failedWrites
  files <- Directory.listDirectory dir
  bytes <- sum <$> traverse (Directory.getFileSize . (dir </>)) files
  hPutStrLn csv $
    comma
      [ show scenario
      , show roundNo
      , show live
      , show volatile
      , show pending
      , show historical
      , show (length files)
      , show bytes
      , show failures
      ]
  hFlush csv
 where
  classify (!volatile, !pending) (PerasRoundNo r, action) = do
    before <- readIORef readCount
    result <- action
    after <- readIORef readCount
    case result of
      Nothing -> fail "an indexed certificate is unavailable"
      Just _
        | after > before -> pure (volatile, pending)
        | r < boundary -> pure (volatile, pending + 1)
        | otherwise -> pure (volatile + 1, pending)
  comma [] = ""
  comma (x : xs) = x <> concatMap (',' :) xs
