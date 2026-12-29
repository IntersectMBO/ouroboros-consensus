module Test.Consensus.Leios.LeiosFetch.Timing (tests) where

import Control.Exception (evaluate)
import Control.Monad.Class.MonadTime.SI (Time (Time))
import NoThunks.Class (noThunks)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Timing
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "head timing"
    [ testCase "stored clock facts retain no deferred runtime predicates or selectors" $ do
        inputs0 <- inputs 1000
        let arrival = Time (snapshotTransfer inputs0 + snapshotRtt inputs0)
            continuous = snapshotTransfer inputs0 > 0
        clock <- evaluate (sent arrival continuous inputs0)
        noThunks [] clock >>= maybe (pure ()) (assertFailure . show)
    , testCase "raw RTT freshness, cap and invalid samples" $ do
        conservativeRtt (Time 31) Nothing @?= 0.5
        conservativeRtt (Time 30) (Just (RttObservation 0.1 (Time 0))) @?= 0.15
        conservativeRtt (Time 31) (Just (RttObservation 0.1 (Time 0))) @?= 0.5
        conservativeRtt (Time 0) (Just (RttObservation 1 (Time 0))) @?= 0.5
        conservativeRtt (Time 0) (Just (RttObservation 0 (Time 0))) @?= 0.5
        conservativeRtt (Time 0) (Just (RttObservation 0.1 (Time 1))) @?= 0.5
    , testCase "startup cumulative windows and widened maximum payload" $ do
        initialRounds 14600 0 @?= Right 1
        initialRounds 14600 43800 @?= Right 2
        initialRounds 14600 43801 @?= Right 3
        initialRounds 1 maxBound @?= Right 32
        initialRounds 0 10 @?= Left "zero initial window"
    , testCase "actual request transfer and capped startup compete" $ do
        s <- inputs 65536
        snapshotTransfer s @?= fromRational (65536 * 8 / 300000)
        snapshotCold s @?= 0.45
        small <- inputs 20000
        snapshotTransfer small @?= fromRational (20000 * 8 / 300000)
        snapshotCold small @?= 0.3
        solo <- inputs 32768
        snapshotTransfer solo @?= fromRational (32768 * 8 / 300000)
        snapshotCold solo @?= 0.3
        s14 <- inputs 14600
        snapshotCold s14 @?= 0.15
        s43 <- inputs 43800
        snapshotCold s43 @?= 0.3
        s102 <- inputs 102200
        snapshotCold s102 @?= 0.45
        s103 <- inputs 102201
        snapshotCold s103 @?= 0.5
    , testCase "spend transit once and exclude the previous local handler" $ do
        s <- inputs 1000
        let fresh = sent (Time 0) False s
        deadline Nothing fresh @?= Time 0.3
        deadline (Just (Time 0.1)) fresh @?= Time 0.3
        deadline (Just (Time 0.2)) fresh @?= Time 0.35
        deadline (Just (Time 0.7)) fresh @?= Time 0.85
    , testCase "use the continuous pipeline allowance only while busy" $ do
        s <- inputs 20000
        let slow = s{snapshotTransfer = 0.1}
        deadline Nothing (sent (Time 1) True slow) @?= Time 1.3
        deadline Nothing (sent (Time 1) False slow) @?= Time 1.45
    ]
 where
  inputs bytes =
    either (\err -> assertFailure err >> fail "unreachable") pure $
      snapshot defaultLeiosFetchStaticEnv (Time 0) (Just (RttObservation 0.1 (Time 0))) bytes
