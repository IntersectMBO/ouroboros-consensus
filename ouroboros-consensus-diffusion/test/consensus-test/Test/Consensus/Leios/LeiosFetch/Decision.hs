{-# LANGUAGE OverloadedRecordDot #-}

-- | Acquisition and election focus. Assignment and credit tests live next to
-- the corresponding client and request-state tests.
module Test.Consensus.Leios.LeiosFetch.Decision (tests) where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Slotting.Slot (SlotNo (..), WithOrigin (..))
import qualified Data.ByteString.Short as SBS
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import qualified Data.Set as Set
import Ouroboros.Consensus.Forecast (OutsideForecastRange (..))
import Ouroboros.Consensus.Leios.Types (ElectionId (..), EndorserBlockHash, LeiosPoint (..), TxHash)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.Util.IOLike (Time (..), atomically, flushTQueue)
import System.Random (mkStdGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "decision"
    [ testCase "a forge and a definitively invalid body both stop subsequent requests" test_terminalBodies
    , testCase
        "a body beyond the forecast can be requested when the forecast catches up"
        test_bodyBeyondForecastKept
    , testCase "ChainSync offers provide trusted bounds even beyond the forecast" test_trustedBounds
    , testCase
        "job assignment draws within the least-requested bucket, at random, respecting exclusions"
        test_pickJobs
    , testCase "a stray copy of a completed job does not cover the remaining job" $ do
        let misses = IntMap.fromList [(i, (txHashOf i, 100)) | i <- [0, 1]]
            pool = Jobs.completeJob (Jobs.MkLeiosJobId 1) (Jobs.mkJobPool 200 1 misses)
        Jobs.allJobsCovered (IntSet.singleton 1) pool @?= False
        Jobs.allJobsCovered (IntSet.singleton 0) pool @?= True
    , testGroup
        "focus"
        [ testCase "a verified certificate for an election older than the pruned slot changes nothing" $
            test_focusCertifiedPruned
        , testCase
            "a verified certificate moves its election onto an endorser block that lost the announcement race"
            test_focusCertifiedEb
        , testCase "certified points are pruned and cannot be reintroduced by an old certificate" $
            test_pruneCertified
        , testCase
            "a certificate promotes the same focused hash without disturbing acquisition"
            test_focusPromotion
        , testCase "certification wins over an announced match in either election order" test_pointFocusOrder
        , testCase "certification of another hash or slot does not certify this point" test_pointFocusRange
        ]
    , testGroup
        "fetch priority"
        [ testCase "freshest window oldest-first, then rest freshest-first" $
            test_fetchPriorityOrder
        , testCase "certified points precede both other tiers, oldest first" $
            test_certifiedPriorityOrder
        , testCase "certified points precede other points while syncing" $
            test_certifiedPrioritySyncing
        ]
    ]

test_fetchPriorityOrder :: IO ()
test_fetchPriorityOrder =
  map (unSlot . (.pointSlotNo)) (cert ++ hi ++ lo)
    @?= [90, 95, 100, 101, 105, 89, 50, 0]
 where
  (cert, hi, lo) = fetchPriorityTiers (Just (SlotNo 100, 10)) offers
  offers = [(point a 'x', AnnouncedFocus (eb 'x'), point a 'x') | a <- [0, 105, 90, 50, 100, 89, 101, 95]]
  unSlot (SlotNo n) = n

test_certifiedPriorityOrder :: IO ()
test_certifiedPriorityOrder =
  fetchPriorityTiers (Just (SlotNo 100, 10)) offers
    @?= ([0, 95, 100], [90, 101, 105], [89, 50])
 where
  focus a = if a `elem` [100, 0, 95] then CertifiedFocus (eb 'x') else AnnouncedFocus (eb 'x')
  offers = [(point a 'x', focus a, a) | a <- [0, 105, 90, 50, 100, 89, 101, 95]]

test_certifiedPrioritySyncing :: IO ()
test_certifiedPrioritySyncing =
  fetchPriorityTiers Nothing offers
    @?= ([50, 95], [0, 90, 100], [])
 where
  focus a = if a `elem` [50, 95] then CertifiedFocus (eb 'x') else AnnouncedFocus (eb 'x')
  offers = [(point a 'x', focus a, a) | a <- [100, 95, 90, 50, 0]]

referenced :: LeiosPoint -> LeiosOutstanding Int
referenced p =
  focusElectionIfUnfocused (ElectionId (pointSlotNo p) fixtureElectee) (pointEbHash p) $
    recordReferencedPoint p SNothing $
      emptyLeiosOutstanding (mkStdGen 0) 0

test_terminalBodies :: IO ()
test_terminalBodies = do
  let p = point 1 'a'
      out = referenced p
      forged = fst (holdForgedEb (ElectionId 1 fixtureElectee) (eb 'a') 1024 out)
  mapM_
    ( \state -> do
        workStillNeeded (L.Body p) state @?= False
        workStillNeeded (L.Job p 0) state @?= False
    )
    [forged, acquireEbBody p Jobs.emptyJobPool out]

test_bodyBeyondForecastKept :: IO ()
test_bodyBeyondForecastKept = do
  rt <- R.newRuntime defaultLeiosFetchStaticEnv
  let p = point 1 'a'
      offer = PeerOffers (Map.singleton p (1024, SNothing)) Map.empty
      plan forecast = assignRequests rt (Time 0) forecast Nothing (Map.singleton 0 offer)
  client <- atomically $ R.openClient rt 0 False (pure Nothing)
  state <- plan (\slot -> Left (OutsideForecastRange Origin slot slot)) (referenced p)
  let queued = map (R.workOf . R.commandRequest) <$> atomically (flushTQueue (R.clientQueue client))
  queued >>= (@?= [])
  _ <- plan (const (Right maxBound)) state
  queued >>= (@?= [L.Body p])

test_trustedBounds :: IO ()
test_trustedBounds = do
  rt <- R.newRuntime defaultLeiosFetchStaticEnv
  let p = point 1 'a'
      offer = PeerOffers (Map.singleton p (1024, (SJust maxBound))) Map.empty
      forecast slot = Left (OutsideForecastRange Origin slot slot)
  client <- atomically $ R.openClient rt 0 False (pure Nothing)
  _ <-
    assignRequests rt (Time 0) forecast Nothing (Map.singleton 0 offer) (referenced p)
  queued <- atomically (flushTQueue (R.clientQueue client))
  map (R.workOf . R.commandRequest) queued @?= [L.Body p]

test_focusCertifiedPruned :: IO ()
test_focusCertifiedPruned =
  ( Map.size (elFocus outstanding)
  , Map.size (ebState outstanding)
  )
    @?= (0, 0)
 where
  outstanding =
    focusCertifiedEb (ElectionId (SlotNo 10) fixtureElectee) (eb 'a') $
      emptyLeiosOutstanding (mkStdGen 0) (SlotNo 20)

-- | An announcement focuses an election on its endorser block, and a second
-- announcement for that election does not move the focus. A verified
-- certificate for the second does, and tracks its point, so a peer offering
-- both is asked only for the certified one. Its offer of the other is kept, in
-- case some election fetches that later.
test_focusCertifiedEb :: IO ()
test_focusCertifiedEb = do
  Map.lookup elId (elFocus announced) @?= Just (AnnouncedFocus (eb 'a'))
  Map.lookup elId (elFocus certified) @?= Just (CertifiedFocus (eb 'b'))
  Map.member pB (ebState certified) @?= True
  pointFocus pB certified @?= SJust (CertifiedFocus (eb 'b'))
  workStillNeeded (L.Body pA) certified @?= False
  workStillNeeded (L.Body pB) certified @?= True
 where
  elId = ElectionId (SlotNo 10) fixtureElectee
  pA = point 10 'a'
  pB = point 10 'b'
  -- The first announcement takes the election's focus and tracks its point;
  -- the second changes nothing.
  announced =
    focusElectionIfUnfocused elId (eb 'b')
      . focusElectionIfUnfocused elId (eb 'a')
      . recordReferencedPoint pA SNothing
      $ emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0)
  certified = focusCertifiedEb elId (eb 'b') announced

test_pruneCertified :: IO ()
test_pruneCertified = do
  elFocus pruned @?= Map.singleton (ElectionId (SlotNo 20) fixtureElectee) (CertifiedFocus (eb 'b'))
  elFocus (focusCertifiedEb (ElectionId (SlotNo 10) fixtureElectee) (eb 'a') pruned)
    @?= elFocus pruned
 where
  pruned =
    pruneOutstandingToImmTip (SlotNo 20)
      . focusCertifiedEb (ElectionId (SlotNo 10) fixtureElectee) (eb 'a')
      . focusCertifiedEb (ElectionId (SlotNo 20) fixtureElectee) (eb 'b')
      $ emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0)

test_focusPromotion :: IO ()
test_focusPromotion = do
  pointFocus p announced @?= SJust (AnnouncedFocus (eb 'a'))
  pointFocus p certified @?= SJust (CertifiedFocus (eb 'a'))
  ebState certified @?= ebState announced
  -- A later announcement cannot demote the certified focus.
  elFocus (focusElectionIfUnfocused elId (eb 'b') certified) @?= elFocus certified
 where
  p = point 10 'a'
  elId = ElectionId (SlotNo 10) fixtureElectee
  announced =
    acquireEbBody p (newLeiosJobPool defaultLeiosFetchStaticEnv (IntMap.singleton 0 (txHashOf 0, 100))) $
      referenced p
  certified = focusCertifiedEb elId (eb 'a') announced

-- The map orders by election, independently of whether a focus is certified.
test_pointFocusOrder :: IO ()
test_pointFocusOrder =
  mapM_
    check
    [ [AnnouncedFocus (eb 'a'), CertifiedFocus (eb 'a')]
    , [CertifiedFocus (eb 'a'), AnnouncedFocus (eb 'a')]
    ]
 where
  check focuses =
    pointFocus
      (point 10 'a')
      (emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0))
        { elFocus = Map.fromList (zip elections focuses)
        }
      @?= SJust (CertifiedFocus (eb 'a'))
  elections = [ElectionId (SlotNo 10) (KeyHash (UnsafeHash (SBS.replicate 28 n))) | n <- [0, 1]]

test_pointFocusRange :: IO ()
test_pointFocusRange = do
  pointFocus (point 10 'a') outstanding @?= SJust (AnnouncedFocus (eb 'a'))
  pointFocus (point 10 'c') outstanding @?= SNothing
 where
  outstanding =
    (emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0))
      { elFocus =
          Map.fromList
            [ (ElectionId (SlotNo 9) fixtureElectee, CertifiedFocus (eb 'a'))
            , (ElectionId (SlotNo 10) fixtureElectee, AnnouncedFocus (eb 'a'))
            , (ElectionId (SlotNo 10) (KeyHash (UnsafeHash (SBS.replicate 28 1))), CertifiedFocus (eb 'b'))
            , (ElectionId (SlotNo 11) fixtureElectee, CertifiedFocus (eb 'a'))
            ]
      }

test_pickJobs :: IO ()
test_pickJobs = do
  -- across seeds the draw isn't pinned to the lowest id, and every draw is a
  -- real job id.
  let drawn = Set.fromList [i | s <- [0 .. 99], Just i <- [pickId pool0 IntSet.empty s]]
  assertBool "shuffles: more than one distinct job is drawn" (Set.size drawn > 1)
  assertBool "only ever draws real job ids" (drawn `Set.isSubsetOf` Set.fromList [0 .. 5])
  -- an excluded job is never drawn: exclude all but job 5.
  Set.fromList [i | s <- [0 .. 50], Just i <- [pickId pool0 (IntSet.fromList [0 .. 4]) s]]
    @?= Set.singleton 5
  -- the least-requested bucket wins regardless of the draw: force job 0 to
  -- multiplicity 1 (by excluding the rest), then an unrestricted draw comes
  -- only from the still-least-requested jobs 1..5, never job 0.
  case Jobs.pickLeastRequestedJobExcept (mkStdGen 0) (IntSet.fromList [1 .. 5]) pool0 of
    Nothing -> assertFailure "forced pick of the sole non-excluded job failed"
    Just (_jid, _job, pool1, _prng') -> do
      let drawnFromPool1 = Set.fromList [i | s <- [0 .. 50], Just i <- [pickId pool1 IntSet.empty s]]
      assertBool
        "least-requested bucket wins: job 0 (multiplicity 1) is not drawn"
        (not (0 `Set.member` drawnFromPool1))
      assertBool "still shuffles among the least-requested jobs" (Set.size drawnFromPool1 > 1)
 where
  misses = IntMap.fromList [(off, (txHashOf off, 100)) | off <- [0 .. 5]]
  -- 'maxJobTxCount' 1 makes each tx its own job, so job ids 0..5 all start at
  -- multiplicity 0 (one bucket).
  pool0 = Jobs.mkJobPool 1000000 1 misses
  pickId pool excluded s =
    case Jobs.pickLeastRequestedJobExcept (mkStdGen s) excluded pool of
      Just (Jobs.MkLeiosJobId i, _job, _pool', _prng') -> Just i
      Nothing -> Nothing

fixtureElectee :: KeyHash r
fixtureElectee = KeyHash $ UnsafeHash $ SBS.pack (replicate 28 0)

point :: Word -> Char -> LeiosPoint
point slot c = MkLeiosPoint (SlotNo (fromIntegral slot)) (eb c)

-- | Distinct tx hash from an offset.
txHashOf :: Int -> TxHash
txHashOf i = UnsafeHash $ SBS.pack $ replicate 32 (fromIntegral i)

-- | Distinct EB hash from a Char.
eb :: Char -> EndorserBlockHash
eb c = UnsafeHash $ SBS.pack $ replicate 32 (fromIntegral (fromEnum c))
