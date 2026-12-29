module Test.Consensus.Leios.LeiosFetch.Coverage (tests) where

import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Coverage
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "confirmed payload coverage"
    [ testCase "count the transactions in two disjoint jobs" $ do
        let progress = beginCoverage 100 40 >>= confirmJob 20 1 >>= confirmJob 40 3
        (progress >>= finishCoverage False) @?= Just (ClosureSummary 100 40 60 4 (Just 60) False)
    , testCase "all local includes empty closures" $
        mapM_
          ( \n -> do
              let result = beginCoverage n n >>= finishCoverage False
              result @?= Just (ClosureSummary n n 0 0 (Just 0) False)
          )
          [0, 100]
    , testCase "forge preserves earlier network evidence without crediting its own bytes" $ do
        let value = beginCoverage 100 20 >>= confirmJob 30 1
        (value >>= finishCoverage True) @?= Just (ClosureSummary 100 70 30 1 (Just 80) True)
        finishCoverage True (beginForgedCoverage 100)
          @?= Just (ClosureSummary 100 100 0 0 Nothing True)
    , testCase "invalid or unconfirmed origins are not invented" $ do
        beginCoverage 50 51 @?= Nothing
        (beginCoverage 50 10 >>= confirmJob 41 1) @?= Nothing
        (beginCoverage 50 10 >>= confirmJob 39 1 >>= finishCoverage False) @?= Nothing
    ]
