{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Consensus.Ledger.Tables.Diff
  ( lawsTestOne
  , tests
  ) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Data.Foldable as F
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Typeable
import Ouroboros.Consensus.Ledger.Tables.Diff
import Test.QuickCheck.Classes
import Test.Tasty (TestTree, mkTimeout, testGroup)
import Test.Tasty.Bench (RelStDev (..), measureCpuTime, whnf)
import Test.Tasty.QuickCheck hiding (Negative, Positive)
import Test.Util.QuickCheck (le)
import Test.Util.TestEnv (adjustQuickCheckTests)

tests :: TestTree
tests =
  testGroup
    "Test.Consensus.Ledger.Tables.Diff"
    [ testGroup
        "quickcheck-classes"
        [ lawsTestOne
            (Proxy @(Diff K V))
            [ semigroupLaws
            , monoidLaws
            ]
        ]
    , testGroup
        "Applying diffs"
        [ testProperty "prop_diffThenApply" prop_diffThenApply
        , testProperty "prop_applyMempty" prop_applyMempty
        , testProperty "prop_applySum" prop_applySum
        , testProperty "prop_applyDiffNumInsertsDeletes" prop_applyDiffNumInsertsDeletes
        , testProperty "prop_applyDiffNumInsertsDeletesExact" prop_applyDiffNumInsertsDeletesExact
        ]
    , testGroup
        "Computing diffs"
        [ testProperty "prop_diffLeavesKeptValuesUncompared" prop_diffLeavesKeptValuesUncompared
        , adjustQuickCheckTests (const 10) $
            testProperty "prop_diffCostFollowsChanges" prop_diffCostFollowsChanges
        ]
    ]

{------------------------------------------------------------------------------
  Running laws in test trees
------------------------------------------------------------------------------}

lawsTest :: Laws -> TestTree
lawsTest Laws{lawsTypeclass, lawsProperties} =
  testGroup lawsTypeclass $
    fmap (uncurry testProperty) lawsProperties

lawsTestOne :: Typeable a => Proxy a -> [Proxy a -> Laws] -> TestTree
lawsTestOne p tts =
  testGroup (show $ typeOf p) (fmap (\f -> lawsTest $ f p) tts)

{------------------------------------------------------------------------------
  Applying diffs
------------------------------------------------------------------------------}

type K = Int
type V = Char

-- | Applying a diff computed from a source and target value should
-- produce the target value.
prop_diffThenApply :: Map K V -> Map K V -> Property
prop_diffThenApply x y = applyDiff x (diff x y) === y

-- | Applying an empty diff is the identity function.
prop_applyMempty :: Map K V -> Property
prop_applyMempty x = applyDiff x mempty === x

-- | Applying a sum of diffs is equivalent to applying each @'Diff'@
-- separately (in order).
prop_applySum :: Map K V -> [Diff K V] -> Property
prop_applySum x ds = F.foldl' applyDiff x ds === applyDiff x (foldMap' id ds)

-- | Applying a @'Diff' d@ to a @'Map' m@ increases the size of @m@ by exactly
-- @numInserts d - numDeletes d@ if @d@ inserts only new keys and @d@ only
-- deletes existing keys.
--
-- Diffing two 'Map's that have disjoint keysets creates exactly a diff @d@ that
-- only inserts new keys and deletes existing keys.
prop_applyDiffNumInsertsDeletesExact :: Map K V -> Map K V -> Property
prop_applyDiffNumInsertsDeletesExact m1 m2 =
  Map.keysSet m1 `Set.disjoint` Map.keysSet m2 ==>
    Map.size (applyDiff m1 d)
      === Map.size m1 + numInserts d - numDeletes d
 where
  d = diff m1 m2

-- | Applying a @'Diff' d@ to a @'Map' m@ may increase/decrease the size of @m@
-- up to bounds depending on the number of inserts and deletes in @d@.
--
-- * The size of @m@ may /decrease/ by up to the number of deletes in @d@. This
--   happens if @d@ does not insert any new keys.
-- * The size of @m@ may /increase/ by up to the number of inserts in @d@. This
--   if @d@ does not delete any existing keys.
prop_applyDiffNumInsertsDeletes :: Map K V -> Diff K V -> Property
prop_applyDiffNumInsertsDeletes m d =
  lb `le` n' .&&. n' `le` ub
 where
  n = Map.size m
  nInserts = numInserts d
  nDeletes = numDeletes d
  n' = Map.size (applyDiff m d)
  lb = n - nDeletes
  ub = n + nInserts

{------------------------------------------------------------------------------
  Computing diffs
------------------------------------------------------------------------------}

-- | A value that must not be compared, standing for one that is too costly to.
newtype Uncomparable = Uncomparable Int
  deriving newtype (Show, Arbitrary)

instance Eq Uncomparable where
  _ == _ = error "Uncomparable values are never compared"

-- | Diffing a table against itself with some keys deleted and some inserted
-- yields exactly those deletes and inserts, without comparing the values it
-- keeps.
prop_diffLeavesKeptValuesUncompared ::
  Map K Uncomparable -> Set K -> Map K Uncomparable -> Property
prop_diffLeavesKeptValuesUncompared m dels ins =
  fmap delta d === fmap delta expected
 where
  ins' = ins `Map.withoutKeys` Map.keysSet m
  Diff d = diff m (ins' `Map.union` (m `Map.withoutKeys` dels))
  expected = fmap (const Delete) (m `Map.restrictKeys` dels) <> fmap Insert ins'
  delta = \case
    Insert (Uncomparable v) -> Just v
    Delete -> Nothing

-- | A table whose values are costly to compare, each a map of hundreds of
-- entries.
newtype CostlyTable = CostlyTable (Map K (Map Int Int))

instance Show CostlyTable where
  show (CostlyTable t) =
    "CostlyTable of "
      <> show (Map.size t)
      <> " values of "
      <> show (maybe 0 (Map.size . snd) (Map.lookupMin t))
      <> " entries"

instance Arbitrary CostlyTable where
  arbitrary = do
    n <- choose (100, 200)
    m <- choose (100, 300)
    pure $ CostlyTable $ Map.fromList [(k, Map.fromList [(i, k + i) | i <- [1 .. m]]) | k <- [1 .. n]]

-- | Diffing a table against a small edit of itself takes a fraction of the time
-- it takes against equal copies of its values, however costly they are to
-- compare.
prop_diffCostFollowsChanges :: CostlyTable -> Set K -> Set K -> Property
prop_diffCostFollowsChanges (CostlyTable t) dels ins = ioProperty $ do
  (table, edited, copies) <-
    evaluate $
      force
        ( t
        , Map.fromSet (const Map.empty) (ins `Set.difference` Map.keysSet t)
            `Map.union` (t `Map.withoutKeys` dels)
        , fmap (Map.fromList . Map.toList) t
        )
  let time m = measureCpuTime (mkTimeout 500000) (RelStDev 0.05) (whnf (size . diff table) m)
  tEdited <- time edited
  tCopies <- time copies
  pure $
    counterexample ("edited " <> show tEdited <> " s, copies " <> show tCopies <> " s") $
      tEdited < tCopies / 2

{------------------------------------------------------------------------------
  Plain @'Arbitrary'@ instances
------------------------------------------------------------------------------}

deriving newtype instance
  (Ord k, Arbitrary k, Arbitrary v) =>
  Arbitrary (Diff k v)

instance Arbitrary v => Arbitrary (Delta v) where
  arbitrary =
    oneof
      [ Insert <$> arbitrary
      , pure Delete
      ]
  shrink de = case de of
    Insert x -> Insert <$> shrink x
    Delete -> []
