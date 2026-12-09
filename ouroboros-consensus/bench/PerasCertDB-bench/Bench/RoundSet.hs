-- | Compare the historical interval index with the previous Data.Set index.
module Bench.RoundSet (roundSetBenchmarks) where

import Data.List (foldl')
import qualified Data.Set as Set
import Ouroboros.Consensus.Peras.Types (PerasRoundNo (..))
import qualified Ouroboros.Consensus.Storage.PerasCertDB.RoundSet as RoundSet
import Test.Tasty.Bench

roundSetBenchmarks :: [Benchmark]
roundSetBenchmarks =
  [ bgroup
      "round-index"
      [ bgroup
          "build-10000"
          [ benchBuild "ascending-contiguous" contiguous
          , benchBuild "descending-contiguous" (reverse contiguous)
          , benchBuild "ascending-fragmented" fragmented
          ]
      , bgroup
          "insert-near-top-10000-fragmented"
          [ bench "interval" $ whnf (RoundSet.intervalCount . (`RoundSet.insert` intervalIndex)) nearTop
          , bench "set" $ whnf (Set.size . (`Set.insert` setIndex)) nearTop
          ]
      , bgroup
          "lookup-128-after-middle-10000-fragmented"
          [ bench "interval" $ whnf (length . (\r -> RoundSet.takeAfter r 128 intervalIndex)) middle
          , bench "set" $
              whnf (length . Set.toAscList . Set.take 128 . (\r -> snd $ Set.split r setIndex)) middle
          ]
      ]
  ]
 where
  contiguous = map PerasRoundNo [1 .. 10000]
  fragmented = map (PerasRoundNo . (* 4)) [1 .. 10000]
  nearTop = PerasRoundNo 39999
  middle = PerasRoundNo 20000
  intervalIndex = RoundSet.fromList fragmented
  setIndex = Set.fromList fragmented

benchBuild :: String -> [PerasRoundNo] -> Benchmark
benchBuild name rounds =
  bgroup
    name
    [ bench "interval" $ whnf (RoundSet.intervalCount . RoundSet.fromList) rounds
    , bench "set" $ whnf (Set.size . foldl' (flip Set.insert) Set.empty) rounds
    ]
