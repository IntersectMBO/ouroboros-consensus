{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

-- | A set of rounds represented by disjoint, non-adjacent inclusive ranges.
-- The highest range is kept separately, making inserts at either end of that
-- range constant-time unless they bridge it to the preceding range.
module Ouroboros.Consensus.Storage.PerasCertDB.RoundSet
  ( RoundSet
  , empty
  , singleton
  , insert
  , member
  , fromList
  , toSet
  , takeAfter
  , intervalCount
  ) where

import Data.List (foldl', sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.Peras.Types (PerasRoundNo (..))

-- The map contains every interval except the highest one. The final field
-- caches the map's highest interval, if any.
data RoundSet = RoundSet !(Map Word64 Word64) !(Maybe (Word64, Word64)) !(Maybe (Word64, Word64))
  deriving (Eq, Show, Generic, NoThunks)

empty :: RoundSet
empty = RoundSet Map.empty Nothing Nothing

singleton :: PerasRoundNo -> RoundSet
singleton (PerasRoundNo r) = RoundSet Map.empty (Just (r, r)) Nothing

instance Semigroup RoundSet where
  a <> RoundSet rest (Just (lo, hi)) _
    | Map.null rest && lo == hi = insert (PerasRoundNo lo) a
  RoundSet _ Nothing _ <> b = b
  a <> RoundSet _ Nothing _ = a
  a <> b = fromIntervals (intervals a <> intervals b)

instance Monoid RoundSet where
  mempty = empty

adjacent :: Word64 -> Word64 -> Bool
adjacent a b = a /= maxBound && a + 1 == b

member :: PerasRoundNo -> RoundSet -> Bool
member (PerasRoundNo r) (RoundSet rest top _) =
  case top of
    Just (lo, hi) | r >= lo -> r <= hi
    _ -> maybe False (\(_, hi) -> r <= hi) (Map.lookupLE r rest)

insert :: PerasRoundNo -> RoundSet -> RoundSet
insert (PerasRoundNo r) (RoundSet rest Nothing previous) = RoundSet rest (Just (r, r)) previous
insert (PerasRoundNo r) s@(RoundSet rest (Just (lo, hi)) previous)
  | r >= lo =
      if r <= hi
        then s
        else
          if adjacent hi r
            then RoundSet rest (Just (lo, r)) previous
            else RoundSet (Map.insert lo hi rest) (Just (r, r)) (Just (lo, hi))
  | adjacent r lo =
      case previous of
        Just (prevLo, prevHi)
          | adjacent prevHi r ->
              let remaining = Map.deleteMax rest
               in RoundSet remaining (Just (prevLo, hi)) (Map.lookupMax remaining)
        _ -> RoundSet rest (Just (r, hi)) previous
  | otherwise =
      let remaining = insertOlder r rest
       in RoundSet remaining (Just (lo, hi)) (Map.lookupMax remaining)

insertOlder :: Word64 -> Map Word64 Word64 -> Map Word64 Word64
insertOlder r ranges =
  case Map.lookupLE r ranges of
    Just (_, hi) | r <= hi -> ranges
    previous ->
      let (newLo, remaining) = case previous of
            Just (lo, hi) | adjacent hi r -> (lo, Map.delete lo ranges)
            _ -> (r, ranges)
       in case Map.lookupGE r remaining of
            Just (nextLo, nextHi)
              | adjacent r nextLo ->
                  Map.insert newLo nextHi (Map.delete nextLo remaining)
            _ -> Map.insert newLo r remaining

fromList :: [PerasRoundNo] -> RoundSet
fromList = foldl' (flip insert) empty

intervals :: RoundSet -> [(Word64, Word64)]
intervals (RoundSet rest top _) = Map.toAscList rest <> maybe [] (: []) top

-- General union works on intervals, without expanding long runs into rounds.
fromIntervals :: [(Word64, Word64)] -> RoundSet
fromIntervals = foldl' add empty . merge . sortOn fst
 where
  add (RoundSet ranges Nothing previous) interval = RoundSet ranges (Just interval) previous
  add (RoundSet ranges (Just (lo, hi)) _) interval = RoundSet (Map.insert lo hi ranges) (Just interval) (Just (lo, hi))
  merge [] = []
  merge (x : xs) = go x xs
  go current [] = [current]
  go (lo, hi) ((nextLo, nextHi) : xs)
    | nextLo <= hi || adjacent hi nextLo = go (lo, max hi nextHi) xs
    | otherwise = (lo, hi) : go (nextLo, nextHi) xs

toSet :: RoundSet -> Set PerasRoundNo
toSet = Set.fromDistinctAscList . concatMap expand . intervals
 where
  expand (lo, hi) = map PerasRoundNo [lo .. hi]

-- | Return at most the given number of rounds strictly after the boundary.
takeAfter :: PerasRoundNo -> Int -> RoundSet -> [PerasRoundNo]
takeAfter (PerasRoundNo r) n (RoundSet rest top _)
  | n <= 0 || r == maxBound = []
  | otherwise = take n $ concatMap expand candidates
 where
  containing = case Map.lookupLE r rest of
    Just (lo, hi) | hi > r -> [(lo, hi)]
    _ -> []
  higher = Map.toAscList (snd $ Map.split r rest)
  candidates = containing <> higher <> maybe [] (: []) top
  expand (lo, hi)
    | hi <= r = []
    | otherwise = map PerasRoundNo [max lo (r + 1) .. hi]

intervalCount :: RoundSet -> Int
intervalCount (RoundSet rest top _) = Map.size rest + maybe 0 (const 1) top
