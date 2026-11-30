{-# LANGUAGE BangPatterns #-}

-- | Full-cache population, six lookup hit ratios, and whole-cache eviction.
-- Run ht, ht-slow, and pure in separate processes with +RTS -T -s -N1.
-- ht-slow deliberately constructs a generic handle, while still running in IO.
module Main (main) where

import Cardano.Crypto.Hash (Hash (UnsafeHash), hashToBytes)
import Cardano.Slotting.Slot (SlotNo (..))
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, replicateM_, unless)
import qualified Data.Bits as Bits
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Short as SBS
import Data.List (sort)
import Data.Maybe.Strict (isSJust)
import qualified Data.Set as Set
import qualified Data.Vector.Strict as V
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (getAllocationCounter)
import GHC.Stats
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16)
import Ouroboros.Consensus.Leios.TxCache (newPureLeiosTxCache)
import Ouroboros.Consensus.Leios.TxCache.API
import Ouroboros.Consensus.Leios.TxCache.Optimized
  ( newHashTableLeiosTxCache
  , newHashTableLeiosTxCacheSlowForBenchmark
  )
import Ouroboros.Consensus.Leios.Types
  ( EndorserBlockHash
  , LeiosPoint (..)
  , TxHash
  , maxTxsPerEndorserBlock
  )
import System.Environment (getArgs)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Mem (performMajorGC)

numEbs, txsPerEb :: Int
numEbs = maxLeiosPointCount
txsPerEb = maxTxsPerEndorserBlock

newtype BenchBody = BenchBody ByteString

instance ReferencesTxsByHash BenchBody where
  foldTxReferences f z0 (BenchBody bs) = go z0 0
   where
    n = BS.length bs `div` 32
    go !acc i
      | i >= n = acc
      | otherwise =
          go
            (f acc (UnsafeHash (SBS.toShort (BS.take 32 (BS.drop (i * 32) bs)))) 0)
            (i + 1)

type BenchCache = LeiosTxCache IO () VersionWord16 BenchBody

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let (variant, runs) = case args of
        [] -> ("ht", 200)
        [v, r] -> (v, read r)
        [v] -> (v, 200)
        _ -> error "usage: bench ht|ht-slow|pure [lookup-repetitions] +RTS -T -N1"
  enabled <- getRTSStatsEnabled
  unless enabled $ error "RTS stats must be enabled"
  cache <- case variant of
    "ht" ->
      newHashTableLeiosTxCache
        defaultLeiosTxCacheShift
        0xD1CED00DFEEDFACE
        0x0123456789ABCDEF
    "ht-slow" ->
      newHashTableLeiosTxCacheSlowForBenchmark
        defaultLeiosTxCacheShift
        0xD1CED00DFEEDFACE
        0x0123456789ABCDEF
    "pure" -> newPureLeiosTxCache defaultLeiosTxCacheShift
    _ -> error "variant must be ht, ht-slow or pure"
  putStrLn $ "config," <> show numEbs <> "," <> show txsPerEb <> "," <> show runs
  runBench cache runs

runBench :: BenchCache -> Int -> IO ()
runBench cache runs = do
  ebData <- forM [0 .. numEbs - 1] $ \e -> do
    let !txhs = force $ V.generate txsPerEb (\i -> txhOf (e * txsPerEb + i))
        !bs = BS.concat (map hashToBytes (V.toList txhs))
        !point = MkLeiosPoint (SlotNo (fromIntegral e)) (ebhOf e)
    pure (point, txhs, bs)
  _ <- evaluate (length ebData)
  -- Warm CPU, force input and collect before timing either implementation.
  performMajorGC
  a0 <- getAllocationCounter
  s0 <- getRTSStats
  (_, popNs) <- timedNs $ forM_ ebData $ \(point, txhs, bs) -> do
    summary <- insertBody cache point (BenchBody bs)
    unless (maybe False (const True) summary) $ error "body was not retained"
    _ <-
      insertLandedTxs
        cache
        point
        (V.toList (V.imap (\off txh -> MkLandedTx off txh 0 (TxInserted ())) txhs))
    pure ()
  a1 <- getAllocationCounter
  s1 <- getRTSStats
  putStrLn $
    "population,"
      <> show popNs
      <> ","
      <> show (a0 - a1)
      <> ","
      <> show (gc_elapsed_ns s1 - gc_elapsed_ns s0)
  performMajorGC
  stats <- getRTSStats
  putStrLn $ "residency," <> show (gcdetails_live_bytes (gc stats))
  forM_ [0, 20, 40, 60, 80, 100 :: Int] $ \pct -> do
    probe <- evaluate $ force $ mkProbe pct
    let expected = V.length $ V.filter id $ V.imap (\i _ -> i `mod` 5 < pct `div` 20) probe
        lookupBatch = withLookupTx cache $ \look ->
          V.foldM'
            (\ !hits txh -> (\r -> hits + if isSJust r then 1 else 0) <$> look txh)
            (0 :: Int)
            probe
        checkBatch = do
          hits <- lookupBatch
          unless (hits == expected) $ error $ "bad hit count: " <> show (pct, hits, expected)
    replicateM_ 20 checkBatch
    aBefore <- getAllocationCounter
    times <- forM [1 .. runs] $ \_ -> snd <$> timedNs checkBatch
    aAfter <- getAllocationCounter
    let !med = sort times !! (runs `div` 2)
    putStrLn $
      "lookup,"
        <> show pct
        <> ","
        <> show med
        <> ","
        <> show ((aBefore - aAfter) `div` fromIntegral runs)
    forM_ (zip [1 :: Int ..] times) $ \(i, ns) ->
      putStrLn $ "sample," <> show pct <> "," <> show i <> "," <> show ns
  performMajorGC
  ea0 <- getAllocationCounter
  ((points, count), evictNs) <-
    timedNs $
      evictOlderThanFoldl' cache (SlotNo (fromIntegral numEbs)) (0 :: Int) (\ !n _ -> n + 1)
  ea1 <- getAllocationCounter
  unless (Set.size points == numEbs && count == numEbs * txsPerEb) $
    error $
      "bad eviction counts: " <> show (Set.size points, count)
  putStrLn $ "eviction," <> show evictNs <> "," <> show (ea0 - ea1)
  hits <- withLookupTx cache $ \look ->
    V.foldM' (\ !n txh -> (\r -> n + if isSJust r then 1 else 0) <$> look txh) (0 :: Int) (mkProbe 100)
  unless (hits == 0) $ error "evicted cache is nonempty"

-- Original benchmark's splitmix avalanche and evenly interleaved hit/miss probes.
bytes32 :: Word64 -> ByteString
bytes32 k =
  BSL.toStrict $
    BB.toLazyByteString $
      BB.word64BE (mix (4 * k))
        <> BB.word64BE (mix (4 * k + 1))
        <> BB.word64BE (mix (4 * k + 2))
        <> BB.word64BE (mix (4 * k + 3))
 where
  mix z0 =
    let z1 = (z0 `Bits.xor` (z0 `Bits.shiftR` 30)) * 0xbf58476d1ce4e5b9
        z2 = (z1 `Bits.xor` (z1 `Bits.shiftR` 27)) * 0x94d049bb133111eb
     in z2 `Bits.xor` (z2 `Bits.shiftR` 31)

txhOf :: Int -> TxHash
txhOf = UnsafeHash . SBS.toShort . bytes32 . fromIntegral

ebhOf :: Int -> EndorserBlockHash
ebhOf = UnsafeHash . SBS.toShort . bytes32 . fromIntegral

mkProbe :: Int -> V.Vector TxHash
mkProbe pct = V.generate txsPerEb $ \i ->
  txhOf $
    if i `mod` 5 < pct `div` 20
      then (numEbs `div` 2) * txsPerEb + i
      else numEbs * txsPerEb + i

timedNs :: IO a -> IO (a, Word64)
timedNs act = do
  t0 <- getMonotonicTimeNSec
  !x <- act
  t1 <- getMonotonicTimeNSec
  pure (x, t1 - t0)
