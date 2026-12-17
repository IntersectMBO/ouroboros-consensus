{-# LANGUAGE LambdaCase #-}

-- | 'adoptedBytes' replayed over generated chain histories: under a clock
-- that only moves forward, each step drops some of the newest blocks (a
-- fork) and adopts one to four new blocks at once, as a chain switch does,
-- each seen some time after its slot's onset. At every adoption the whole
-- chain is handed over newest first with each block's age, as the node's
-- watcher does; the exact oracle counts each block once, when it is first
-- adopted, if it was within the window then and newer than every block
-- adopted before it. The window and the slot length vary between histories.
module Test.Consensus.Leios.FreshBytes (tests) where

import Cardano.Slotting.Slot (SlotNo (..), WithOrigin (..))
import Control.Monad.Class.MonadSTM (atomically)
import Control.Monad.IOSim (runSimOrThrow)
import Data.Foldable (for_)
import Data.List as List (foldl')
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Time.Clock (NominalDiffTime)
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime (..), addRelTime)
import Ouroboros.Consensus.Leios.Acquisitions (AcquiredFrom (..))
import Ouroboros.Consensus.Leios.FreshBytes
  ( addAdopted
  , adoptedBytes
  , closureCredit
  , newFreshBytes
  , newestFirst
  , readFreshBytes
  )
import qualified Ouroboros.Network.AnchoredFragment as AF
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)
import Test.Util.Orphans.IOLike ()
import Test.Util.TestBlock (TestBlock, firstBlock, successorBlock)

tests :: TestTree
tests =
  testGroup
    "FreshBytes"
    [ testProperty "replay matches the first-adoption oracle" prop_replay
    , testProperty "the same chain again adds nothing" prop_again
    , testProperty "the counter replays as the oracle" prop_counter
    , testProperty "the lazy walk lists the fragment newest first" prop_newestFirst
    , testProperty "a closure counts if forged, or announced at most the window ago" prop_closureCredit
    ]

-- | A newly adopted block: this many slots after the block before it, of
-- this size, seen this many seconds after its slot's onset (negative: from
-- the near future, as clock skew allows).
data NewBlock = NewBlock Word Int Int
  deriving (Eq, Show)

-- | One step of a history: drop this many of the newest blocks, then adopt
-- these, oldest first.
data Step = Step Word [NewBlock]
  deriving (Eq, Show)

-- | A history: the window, the length of its slots in seconds, and its steps.
data History = History NominalDiffTime NominalDiffTime [Step]
  deriving (Eq, Show)

instance Arbitrary History where
  arbitrary = do
    w <- elements [1, 20, 300, 900]
    History w <$> elements [0.5, 1, 2, 20] <*> listOf (step (round w))
   where
    step w =
      Step
        <$> frequency [(6, pure 0), (1, choose (1, 4))]
        <*> (choose (1, 4) >>= \k -> vectorOf k (newBlock w))
    newBlock w = NewBlock <$> choose (1, 40) <*> choose (0, 90000) <*> delay w
    -- straddle the window: on it, just past it, around it, and early
    delay w = oneof [pure w, pure (w + 1), choose (-2, w + 30), choose (0, 5)]
  shrink (History w slotLength steps) =
    [History w slotLength steps' | steps' <- shrinkList shrinkStep steps]
   where
    shrinkStep (Step dropped new) =
      [Step dropped' new | dropped' <- shrink dropped]
        ++ [Step dropped new' | new' <- shrinkList shrinkNew new, not (null new')]
    shrinkNew (NewBlock gap size delay) =
      [NewBlock gap' size delay | gap' <- shrink gap, gap' > 0]
        ++ [NewBlock gap size' delay | size' <- shrink size]
        ++ [NewBlock gap size delay' | delay' <- shrink delay]

-- | What a replay leaves: the counter, the oracle, the last slot considered,
-- the final chain with its ages, and every chain handed over, in order.
data Replay
  = Replay
      Int
      Int
      (WithOrigin SlotNo)
      [(SlotNo, NominalDiffTime, Int)]
      [[(SlotNo, NominalDiffTime, Int)]]

-- | Replay a history through 'adoptedBytes' and through the oracle. The clock
-- is the latest instant any block has been seen at, and a block's age is the
-- clock less its slot's onset.
replayHistory :: History -> Replay
replayHistory (History w slotLength steps) = Replay got expected lastSlot aged (reverse handed)
 where
  (got, expected, lastSlot, _, _, aged, handed) =
    List.foldl' step (0, 0, Origin, Origin, 0, [], []) steps
  onset (SlotNo s) = fromIntegral s * slotLength
  -- (counter, oracle, last considered, newest ever adopted, clock, chain
  -- newest first with ages, chains handed over newest first)
  step (n, o, considered, newest, clock, chain, hs) (Step dropped new) =
    let keep = drop (fromIntegral dropped) chain
        tipSlot = case keep of
          (s, _, _) : _ -> unSlotNo s
          [] -> 0
        -- the new blocks, oldest first, with their slots
        slotted = zip (tail (scanl (\s (NewBlock gap _ _) -> s + fromIntegral gap) tipSlot new)) new
        clock' = maximum (clock : [onset (SlotNo s) + fromIntegral delay | (s, NewBlock _ _ delay) <- slotted])
        chain' =
          [ (s, clock' - onset s, b)
          | (s, _, b) <- reverse [(SlotNo s, 0, size) | (s, NewBlock _ size _) <- slotted] ++ keep
          ]
        (added, considered') = adoptedBytes w considered chain'
        (o', newest') = List.foldl' oracle (o, newest) slotted
        oracle (acc, nw) (s, NewBlock _ size _)
          | At (SlotNo s) > nw && clock' - onset (SlotNo s) <= w = (acc + size, At (SlotNo s))
          | otherwise = (acc, max nw (At (SlotNo s)))
     in (n + added, o', considered', newest', clock', chain', chain' : hs)

prop_replay :: History -> Property
prop_replay h =
  let Replay got expected _ _ _ = replayHistory h
   in counterexample (show (got, expected)) (got === expected)

prop_again :: History -> Property
prop_again h@(History w _ _) =
  let Replay _ _ lastSlot aged _ = replayHistory h
   in fst (adoptedBytes w lastSlot aged) === 0

-- | The counter itself, fed every chain the replay hands over, ends at the
-- oracle's total.
prop_counter :: History -> Property
prop_counter h@(History w _ _) =
  let Replay _ expected _ _ handed = replayHistory h
      got = runSimOrThrow $ do
        fb <- newFreshBytes w Origin
        for_ handed $ atomically . addAdopted fb
        atomically (readFreshBytes fb)
   in got === fromIntegral expected

-- | A fragment of this many blocks, anchored this many blocks into a chain
-- (zero: at genesis), so the anchor is sometimes a block and the fragment is
-- sometimes empty.
data Fragment = Fragment Int Int
  deriving (Eq, Show)

instance Arbitrary Fragment where
  arbitrary = do
    n <- choose (0, 60)
    k <- choose (0, 3)
    pure (Fragment n k)
  shrink (Fragment n k) =
    [Fragment n' k | n' <- shrink n] ++ [Fragment n k' | k' <- shrink k]

fragmentOf :: Fragment -> AF.AnchoredFragment TestBlock
fragmentOf (Fragment n k) =
  AF.fromOldestFirst anchor (take n rest)
 where
  chain = iterate successorBlock (firstBlock 0)
  (before, rest) = splitAt k chain
  anchor = case reverse before of
    [] -> AF.AnchorGenesis
    b : _ -> AF.anchorFromBlock b

-- | The kernel walks the current chain newest first and stops at the first
-- block past the window; the walk must list exactly what 'AF.toNewestFirst'
-- does, tip first.
prop_newestFirst :: Fragment -> Property
prop_newestFirst f =
  newestFirst af === AF.toNewestFirst af
 where
  af = fragmentOf f

-- | An acquired closure: the window, when it was acquired, where its body came
-- from, and its bytes. A fetched body's onset is given as its age at
-- acquisition, which straddles the window.
data Closure = Closure NominalDiffTime RelativeTime ClosureFrom Int
  deriving (Eq, Show)

data ClosureFrom = Forged | Unannounced | AnnouncedAgo NominalDiffTime
  deriving (Eq, Show)

instance Arbitrary Closure where
  arbitrary = do
    w <- elements [1, 7, 20, 300]
    now <- RelativeTime . fromIntegral <$> choose (0 :: Int, 100000)
    from <-
      frequency
        [ (1, pure Forged)
        , (1, pure Unannounced)
        , (6, AnnouncedAgo <$> age w)
        ]
    Closure w now from <$> choose (0, 2000000)
   where
    -- on the window, just past it, just inside it, anywhere around it, and a
    -- clock skewed into the future
    age w =
      oneof
        [ pure w
        , pure (w + 0.001)
        , pure (w - 0.001)
        , fromIntegral <$> choose (0 :: Int, 2 * round w)
        , negate . fromIntegral <$> choose (1 :: Int, 2)
        ]
  shrink (Closure w now from n) =
    [Closure w now from n' | n' <- shrink n]
      ++ [Closure w now from' n | from' <- shrinkFrom from]
   where
    shrinkFrom = \case
      Forged -> []
      Unannounced -> [Forged]
      AnnouncedAgo a -> Forged : Unannounced : [AnnouncedAgo w | a /= w]

-- | The oracle: all of the closure if forged or announced at most the window
-- ago, else nothing.
prop_closureCredit :: Closure -> Property
prop_closureCredit (Closure w now from n) =
  closureCredit w now acquired n === expected
 where
  (acquired, expected) = case from of
    Forged -> (AcquiredForged, n)
    Unannounced -> (AcquiredFetched SNothing, 0)
    AnnouncedAgo a ->
      ( AcquiredFetched (SJust (addRelTime (negate a) now))
      , if a <= w then n else 0
      )
