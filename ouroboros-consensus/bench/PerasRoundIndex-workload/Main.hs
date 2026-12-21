{-# LANGUAGE BangPatterns #-}

-- | Compare retained index sizes using the same seeded certificate histories.
-- Each index and seed is measured in a separate process.
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftR, xor)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Set as Set
import Data.Word (Word64)
import GHC.Stats (GCDetails (gcdetails_live_bytes), RTSStats (gc), getRTSStats, getRTSStatsEnabled)
import Options.Applicative
import Ouroboros.Consensus.Peras.Types (PerasRoundNo (..))
import qualified Ouroboros.Consensus.Storage.PerasCertDB.RoundSet as Rounds
import System.Environment (getArgs, getExecutablePath)
import System.IO (IOMode (WriteMode), hFlush, hPutStrLn, stderr, withFile)
import System.Mem (performMajorGC)
import System.Process (readProcess)
import Text.Read (readMaybe)

data Config = Config
  { rounds :: Word64
  , failureProbability :: Double
  , gap :: Word64
  , sampleEvery :: Word64
  , runs :: Int
  , firstSeed :: Word64
  , output :: FilePath
  }

main :: IO ()
main = do
  args <- getArgs
  case args of
    "--worker" : workerArgs -> worker workerArgs
    _ -> execParser options >>= runWorkloads

options :: ParserInfo Config
options = info (parser <**> helper) (fullDesc <> progDesc "Compare historical round index sizes")
 where
  parser =
    Config
      <$> option
        auto
        (long "rounds" <> value 350400 <> showDefault <> metavar "N" <> help "Total round numbers")
      <*> option
        auto
        ( long "failure-probability"
            <> value 1e-6
            <> showDefault
            <> metavar "P"
            <> help "Failure probability per eligible attempt"
        )
      <*> option
        auto
        (long "gap" <> value 780 <> showDefault <> metavar "N" <> help "Absent rounds following a failure")
      <*> option
        auto
        ( long "sample-every"
            <> value 5000
            <> showDefault
            <> metavar "N"
            <> help "Sampling interval in rounds"
        )
      <*> option auto (long "runs" <> value 10 <> showDefault <> metavar "N" <> help "Number of seeds")
      <*> option auto (long "seed" <> value 1 <> showDefault <> metavar "N" <> help "First seed")
      <*> strOption (long "output" <> value "round-index-results.csv" <> showDefault <> metavar "FILE")

runWorkloads :: Config -> IO ()
runWorkloads config = do
  let n = rounds config
      p = failureProbability config
      step = sampleEvery config
      count = runs config
      seed = firstSeed config
  unless
    ( n > 0
        && n < maxBound
        && p >= 0
        && p <= 1
        && step > 0
        && count > 0
        && seed > 0
        && toInteger seed + toInteger count - 1 <= toInteger (maxBound :: Word64)
    ) $
    fail "rounds, sample interval, runs and seed must be positive; probability must be in [0,1]"
  executable <- getExecutablePath
  withFile (output config) WriteMode $ \handle -> do
    hPutStrLn
      handle
      "index,seed,rounds,failure_probability,gap,sample_every,round,successes,failures,index_entries,peak_delta_bytes,current_delta_bytes,baseline_live_bytes"
    forM_ [0 .. count - 1] $ \i -> do
      let currentSeed = seed + fromIntegral i
      pair <- forM ["set", "interval"] $ \kind -> do
        response <-
          readProcess
            executable
            [ "--worker"
            , kind
            , show n
            , show p
            , show (gap config)
            , show step
            , show currentSeed
            , "+RTS"
            , "-T"
            , "-RTS"
            ]
            ""
        let parsed =
              traverse (traverse readMaybe . words . map (\c -> if c == ',' then ' ' else c)) (lines response) ::
                Maybe [[Integer]]
        case parsed of
          Just rows | not (null rows) && all ((== 7) . length) rows && head (last rows) == toInteger n -> do
            forM_ rows $ \row ->
              hPutStrLn handle $
                csv ([kind, show currentSeed, show n, show p, show (gap config), show step] <> map show row)
            hFlush handle
            pure rows
          _ -> fail ("unexpected worker output: " <> response)
      case pair of
        [setRows, intervalRows] | map (take 3) setRows == map (take 3) intervalRows -> pure ()
        _ -> fail "paired workloads differ"
      hPutStrLn stderr ("completed seed " <> show currentSeed)
  putStrLn ("Results: " <> output config)

worker :: [String] -> IO ()
worker args = case args of
  [kind, roundsS, pS, gapS, stepS, seedS] -> do
    n <- natural "rounds" roundsS
    p <- maybe (fail "invalid probability") pure (readMaybe pS :: Maybe Double)
    cooldown <- natural "gap" gapS
    step <- natural "sample interval" stepS
    seed <- natural "seed" seedS
    unless (n > 0 && n < maxBound && p >= 0 && p <= 1 && step > 0 && seed > 0) $
      fail "invalid worker parameters"
    enabled <- getRTSStatsEnabled
    unless enabled $ fail "worker requires +RTS -T -RTS"
    case kind of
      "set" -> run n p cooldown step seed Set.empty (\r -> Set.insert (PerasRoundNo r)) Set.size
      "interval" ->
        run n p cooldown step seed Rounds.empty (\r -> Rounds.insert (PerasRoundNo r)) Rounds.intervalCount
      _ -> fail "index must be set or interval"
  _ -> fail "invalid worker arguments"
 where
  natural label s = maybe (fail ("invalid " <> label)) pure (readMaybe s :: Maybe Word64)

run ::
  Word64 -> Double -> Word64 -> Word64 -> Word64 -> a -> (Word64 -> a -> a) -> (a -> Int) -> IO ()
run n p cooldownLength step initialSeed emptyIndex insert count = do
  ref <- newIORef emptyIndex
  baseline <- liveBytes
  putStrLn $ csv (map show [0, 0, 0, 0, 0, 0, toInteger baseline])
  let loop !r !seed !cooldown !successes !failures !peak
        | r > n = pure ()
        | otherwise = do
            let seed' = seed + 0x9e3779b97f4a7c15
                -- The top 53 bits give a uniform Double in [0,1).
                u = fromIntegral (mix seed' `shiftR` 11) / 9007199254740992
                failure = cooldown == 0 && u < p
                success = cooldown == 0 && not failure
                cooldown' = if cooldown > 0 then cooldown - 1 else if failure then cooldownLength else 0
            when success $ do
              index <- readIORef ref
              let !updated = insert r index
              writeIORef ref updated
            let successes' = if success then successes + 1 else successes
                failures' = if failure then failures + 1 else failures
            peak' <-
              if r `mod` step == 0 || r == n
                then do
                  current <- sample ref count baseline
                  size <- count <$> readIORef ref
                  let newPeak = max peak current
                  putStrLn $
                    csv
                      ( map
                          show
                          [ toInteger r
                          , toInteger successes'
                          , toInteger failures'
                          , toInteger size
                          , newPeak
                          , current
                          , toInteger baseline
                          ]
                      )
                  pure newPeak
                else pure peak
            loop (r + 1) seed' cooldown' successes' failures' peak'
  loop 1 initialSeed 0 (0 :: Word64) (0 :: Word64) 0

-- Use the index after collection so it remains live during measurement.
sample :: IORef a -> (a -> Int) -> Word64 -> IO Integer
sample ref count baseline = do
  live <- liveBytes
  index <- readIORef ref
  count index `seq` pure (toInteger live - toInteger baseline)

liveBytes :: IO Word64
liveBytes = performMajorGC >> (gcdetails_live_bytes . gc <$> getRTSStats)

mix :: Word64 -> Word64
mix x =
  let a = (x `xor` (x `shiftR` 30)) * 0xbf58476d1ce4e5b9
      b = (a `xor` (a `shiftR` 27)) * 0x94d049bb133111eb
   in b `xor` (b `shiftR` 31)

csv :: [String] -> String
csv = foldr1 (\x y -> x <> "," <> y)
