module Test.Consensus.Leios.LeiosFetch.PeerPenalty (tests) where

import Control.Monad.Class.MonadTime.SI (Time (..))
import qualified Data.List as List
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.PeerPenalty
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

one :: Penalty
one = chargePenalty (Time 0) emptyPenalty

tests :: TestTree
tests =
  testGroup
    "peer penalty aging"
    [ testCase "empty evidence stays unpenalized" $ do
        effectiveScore (Time 1000000) emptyPenalty @?= zeroScore
    , testCase "isolated stall is forgiven at its inclusive ten-minute boundary" $ do
        assertBool "not early" (scoreValue (effectiveScore (Time 599.999) one) > 0.5)
        effectiveScore (Time 600) one @?= zeroScore
        effectiveScore (Time 600.001) one @?= zeroScore
        -- Even repeated queries do not renew the baseline.
        map (`effectiveScore` one) [Time 0, Time 300, Time 600]
          @?= [effectiveScore (Time 0) one, effectiveScore (Time 300) one, zeroScore]
    , testCase "accumulated evidence takes longer to forgive" $ do
        let eight = iterate (chargePenalty (Time 0)) emptyPenalty !! 8
        scoreValue (effectiveScore (Time 600) eight) @?= 4
        scoreValue (effectiveScore (Time 1200) eight) @?= 2
        scoreValue (effectiveScore (Time 1800) eight) @?= 1
        effectiveScore (Time 2400) eight @?= zeroScore
    , testCase "fresh charge ages old evidence before adding one" $ do
        let two = chargePenalty (Time 0) one
            next = chargePenalty (Time 600) two
        scoreValue (effectiveScore (Time 600) next) @?= 2
        let afterForgiveness = chargePenalty (Time 600) one
        scoreValue (effectiveScore (Time 600) afterForgiveness) @?= 1
        assertBool
          "new stall does not inherit the old expiry"
          (effectiveScore (Time 1199) afterForgiveness > zeroScore)
        effectiveScore (Time 1200) afterForgiveness @?= zeroScore
    , testCase "stale reads cannot amplify and stale charges cannot rewind" $ do
        let first = chargePenalty (Time 100) emptyPenalty
            stale = chargePenalty (Time 50) first
        scoreValue (effectiveScore (Time 0) first) @?= 1
        scoreValue (effectiveScore (Time 100) stale) @?= 2
        scoreValue (effectiveScore (Time 700) stale) @?= 1
    , testCase "continued repeated stalls retain evidence" $ do
        let persistent =
              List.foldl' (flip chargePenalty) emptyPenalty [Time (fromIntegral (n * 60)) | n <- [0 .. 20 :: Int]]
        assertBool
          "frequent defection is not erased"
          (scoreValue (effectiveScore (Time 1200) persistent) > 10)
    , testProperty "arbitrary charge times keep the score finite" $
        forAll (resize 100 (listOf (chooseInt (0, 100000)))) $ \times ->
          let states = scanl (\p t -> chargePenalty (Time (fromIntegral t)) p) emptyPenalty times
              values = map (scoreValue . effectiveScore (Time 0)) (drop 1 states)
           in all (\v -> not (isNaN v || isInfinite v) && v >= 1 && v <= fromIntegral (length times)) values
    ]
