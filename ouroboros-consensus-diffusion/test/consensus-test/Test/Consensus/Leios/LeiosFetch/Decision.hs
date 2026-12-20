{-# LANGUAGE OverloadedRecordDot #-}

module Test.Consensus.Leios.LeiosFetch.Decision (tests) where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Slotting.Slot (SlotNo (..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as SBS
import qualified Data.IntMap.NonEmpty as NEIntMap
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.IntSet.NonEmpty as NEIntSet
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Maybe.Strict (StrictMaybe (..))
import qualified Data.Set as Set
import Ouroboros.Consensus.Leios.Types
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies
  ( LeiosFetchClientContext (lfcOutstanding)
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs
import Ouroboros.Consensus.Util.IOLike (readMVar)
import System.Random (mkStdGen)
import qualified Test.Consensus.Leios.LeiosFetch.Bookkeeping as Bookkeeping
import Test.Consensus.Leios.LeiosFetch.Replies (newContext)
import Test.Tasty
import Test.Tasty.HUnit

type Peer = Int

peerA, peerB :: Peer
peerA = 0
peerB = 1

point :: Word -> Char -> LeiosPoint
point slot tag =
  MkLeiosPoint
    (SlotNo (fromIntegral slot))
    (UnsafeHash (SBS.pack (replicate 32 (fromIntegral (fromEnum tag)))))

txHashOf :: Int -> TxHash
txHashOf n = hashLeiosTx (MkLeiosTx (BS.singleton (fromIntegral n)))

tests :: TestTree
tests =
  testGroup
    "decision semantics"
    [ testCase
        "confirmed jobs complete; missing jobs release only their own picks"
        test_settlePartialReceipt
    , testCase "partial indivisible job remains requestable in full" test_settlePartialJob
    , testCase "late missing receipt cannot release another peer's pick" test_settleRemovedPeer
    , testCase
        "late confirmation completes globally without restoring departed owner"
        test_settleRemovedPeerConfirmed
    , testCase "small default jobs preserve exact fits, short tails and a legal oversized TX" $ do
        let sizes = [9000, 11000, 1, 20000, 32768, 7000, 12000, 1000, 999]
            refs = IntMap.fromList [(off, (txHashOf off, bytes)) | (off, bytes) <- zip [0 ..] sizes]
            pool = newLeiosJobPool defaultLeiosFetchStaticEnv refs
            jobs =
              [ job
              | jid <- IntMap.keys (Jobs.jobMultiplicities pool)
              , Just job <- [Jobs.lookupJob (Jobs.MkLeiosJobId jid) pool]
              ]
        [(IntSet.toAscList offsets, bytes) | Jobs.MkLeiosJob offsets bytes _ <- jobs]
          @?= [([0, 1], 20000), ([2], 1), ([3], 20000), ([4], 32768), ([5, 6, 7], 20000), ([8], 999)]
        [commitment | Jobs.MkLeiosJob _ _ commitment <- jobs]
          @?= map (Jobs.jobCommitmentOfTxs . map (refs IntMap.!)) [[0, 1], [2], [3], [4], [5, 6, 7], [8]]
        assertBool "job reverse index remains exact" (Jobs.hasExactReverseIndex pool)
    , testCase "random least multiplicity drawing retains exclusions and reverse indices" test_pickJobs
    , testCase "consensus voting tiers precede freshest stale work" test_fetchPriorityOrder
    , testCase "certified points precede both other tiers, oldest first" test_certifiedPriorityOrder
    , testCase "certified points precede other points while syncing" test_certifiedPrioritySyncing
    , testCase "priority window arithmetic does not wrap at the maximum slot" $
        fetchPriorityTiers
          (Just (maxBound, maxBound))
          [(MkLeiosPoint maxBound (eb 'x'), AnnouncedFocus (eb 'x'), ())]
          @?= ([], [()], [])
    , testCase "verified certificate refocuses an election and pruning cannot resurrect it" $ do
        (ctx, _) <- newContext
        initial <- readMVar (lfcOutstanding ctx)
        let (election, oldFocus) = Map.findMin (elFocus initial)
            oldHash = case oldFocus of
              AnnouncedFocus h -> h
              CertifiedFocus h -> h
            other = pointEbHash (point 0 'z')
            attempted = focusElectionIfUnfocused election other initial
            certified = focusCertifiedEb election other attempted
            ElectionId slot _ = election
            retired = pruneOutstandingToImmTip (slot + 1) certified
        Map.lookup election (elFocus attempted) @?= Just oldFocus
        Map.lookup election (elFocus certified) @?= Just (CertifiedFocus other)
        Map.member (MkLeiosPoint slot other) (ebState certified) @?= True
        Map.lookup election (elFocus (focusCertifiedEb election oldHash retired)) @?= Nothing
    , testCase "certified points are pruned and cannot be reintroduced by an old certificate" $
        test_pruneCertified
    , testCase
        "a certificate promotes the same focused hash without disturbing acquisition"
        test_focusPromotion
    , testCase "certification wins over an announced match in either election order" test_pointFocusOrder
    , testCase "certification of another hash or slot does not certify this point" test_pointFocusRange
    , Bookkeeping.tests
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

{-------------------------------------------------------------------------------
  Scenarios
-------------------------------------------------------------------------------}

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

-- | Build one request per peer for the same two offsets. A count limit of one
-- gives two independent jobs; two gives one job containing both offsets.
settlementFixture :: Int -> [Peer] -> (LeiosPoint, LeiosBlockTxsRequest, LeiosOutstanding Peer)
settlementFixture maxCount peers = (p, MkLeiosBlockTxsRequest p requestJobs, outstanding)
 where
  p = point 5 'r'
  initial = settlementBase maxCount
  jobIds = [0 .. if maxCount == 1 then 1 else 0]
  jobMap =
    IntMap.fromList
      [ (jid, fromMaybe (error "missing fixture job") (Jobs.lookupJob (Jobs.MkLeiosJobId jid) initial))
      | jid <- jobIds
      ]
  requestJobs =
    fromMaybe (error "empty settlement fixture") $
      NEIntMap.nonEmptyMap $
        jobMap
  ids =
    fromMaybe (error "empty settlement fixture ids") $
      NEIntSet.nonEmptySet $
        IntMap.keysSet jobMap
  pick pool jid =
    case Jobs.pickLeastRequestedJobExcept (mkStdGen 0) (IntSet.delete jid (NEIntSet.toSet ids)) pool of
      Just (_, _, next, _) -> next
      Nothing -> error "could not pick fixture job"
  picked = foldl (\pool _ -> foldl pick pool jobIds) initial peers
  outstanding =
    (emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0))
      { ebState = Map.singleton p (MkEbState SNothing (BodyAcquired picked))
      , requestedJobsPerPeer = Map.fromList [(ppeer, Map.singleton p ids) | ppeer <- peers]
      }

settlementBase :: Int -> Jobs.LeiosJobPool
settlementBase maxCount =
  Jobs.mkJobPool 1000000 maxCount $
    IntMap.fromList [(off, (txHashOf off, 100)) | off <- [0, 1]]

settledPool :: LeiosPoint -> LeiosOutstanding Peer -> Jobs.LeiosJobPool
settledPool p o = case Map.lookup p o.ebState of
  Just (MkEbState _ (BodyAcquired pool)) -> pool
  _ -> error "settlement lost its body"

test_settlePartialReceipt :: IO ()
test_settlePartialReceipt = do
  let (p, req, initial) = settlementFixture 1 [peerA]
      settled = settleTxRequest peerA req (IntSet.singleton 0) initial
      pool = settledPool p settled
  Jobs.lookupJob (Jobs.MkLeiosJobId 0) pool @?= Nothing
  pool @?= Jobs.completeJob (Jobs.MkLeiosJobId 0) (settlementBase 1)
  Map.null settled.requestedJobsPerPeer @?= True
  -- Settling again must not release a pick belonging to another request.
  settledPool p (settleTxRequest peerA req IntSet.empty settled) @?= pool

test_settlePartialJob :: IO ()
test_settlePartialJob = do
  let (p, req, initial) = settlementFixture 2 [peerA]
      settled = settleTxRequest peerA req (IntSet.singleton 0) initial
      pool = settledPool p settled
  pool @?= settlementBase 2
  Map.null settled.requestedJobsPerPeer @?= True

test_settleRemovedPeer :: IO ()
test_settleRemovedPeer = do
  let (p, req, initial) = settlementFixture 1 [peerA, peerB]
      removed = removePeerFromOutstanding peerA initial
      settled = settleTxRequest peerA req IntSet.empty removed
  settledPool p settled @?= settledPool p removed
  let (_, _, onePeer) = settlementFixture 1 [peerB]
  settledPool p settled @?= settledPool p onePeer
  settled.requestedJobsPerPeer @?= removed.requestedJobsPerPeer

test_settleRemovedPeerConfirmed :: IO ()
test_settleRemovedPeerConfirmed = do
  let (p, req, initial) = settlementFixture 1 [peerA, peerB]
      removed = removePeerFromOutstanding peerA initial
      settled = settleTxRequest peerA req (IntSet.fromList [0, 1]) removed
  Jobs.nullJobPool (settledPool p settled) @?= True
  Map.member peerA settled.requestedJobsPerPeer @?= False
  Map.member peerB settled.requestedJobsPerPeer @?= True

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
      focusElectionIfUnfocused elId (eb 'a') $
        recordReferencedPoint p SNothing (emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0))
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

-- | The one pool these tests pretend announced everything.
fixtureElectee :: KeyHash r
fixtureElectee = KeyHash $ UnsafeHash $ SBS.pack (replicate 28 0)

-- | Distinct EB hash from a Char.
eb :: Char -> EndorserBlockHash
eb c = UnsafeHash $ SBS.pack $ replicate 32 (fromIntegral (fromEnum c))
