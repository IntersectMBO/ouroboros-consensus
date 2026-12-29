module Test.Consensus.Leios.LeiosFetch.Assignment (tests) where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Monad (forM, forM_, void)
import qualified Data.ByteString.Short as SBS
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.IntSet.NonEmpty as NEIntSet
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Word (Word32, Word64)
import Ouroboros.Consensus.Leios.Types (ElectionId (..), LeiosPoint (..))
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config as C
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as Jobs
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.PeerPenalty as P
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Util.IOLike
import System.Random (mkStdGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import qualified Test.Tasty.QuickCheck as QC

type RT = R.Runtime IO Int
type Client = R.Client IO Int
type Offers = Map.Map Int PeerOffers

point :: Word64 -> LeiosPoint
point n = MkLeiosPoint (SlotNo n) (UnsafeHash (SBS.replicate 32 (fromIntegral n)))

focus :: Bool -> LeiosPoint -> LeiosOutstanding Int -> LeiosOutstanding Int
focus certified p =
  choose (ElectionId (pointSlotNo p) (KeyHash (UnsafeHash (SBS.replicate 28 0)))) (pointEbHash p)
    . recordReferencedPoint p SNothing
 where
  choose = if certified then focusCertifiedEb else focusElectionIfUnfocused

missing :: [Word64] -> LeiosOutstanding Int
missing = foldr (focus False . point) (emptyLeiosOutstanding (mkStdGen 0) 0)

closure :: Word64 -> [Word32] -> LeiosOutstanding Int -> LeiosOutstanding Int
closure n sizes =
  acquireEbBody (point n) $
    Jobs.mkJobPool 20000 20000 $
      IntMap.fromList
        [(i, (UnsafeHash (SBS.replicate 32 (fromIntegral i)), size)) | (i, size) <- zip [0 ..] sizes]

offers :: [(Int, Time)] -> [Word64] -> Offers
offers peers slots =
  Map.fromList
    [ (peer, PeerOffers (entries (1000, SNothing)) (entries time))
    | (peer, time) <- peers
    ]
 where
  entries v = Map.fromList [(point n, v) | n <- slots]

open :: RT -> Int -> IO Client
open rt peer = atomically $ R.openClient rt peer False (pure Nothing)

plan :: RT -> Offers -> LeiosOutstanding Int -> IO (LeiosOutstanding Int)
plan rt = assignRequests rt (Time 0) (const (Right maxBound)) (Just (100, 10))

commands :: Client -> IO [LeiosFetchRequest]
commands client = atomically $ map R.commandRequest <$> flushTQueue (R.clientQueue client)

works :: Client -> IO [L.Work LeiosPoint]
works client = map R.workOf <$> commands client

new :: IO RT
new = R.newRuntime C.defaultLeiosFetchStaticEnv

-- Some slots have competing elections, some EBs have multiple elections
-- pointing at them and an election can name a point with no offer.
checkFocus :: [(SlotNo, Word64, Bool)] -> IO QC.Property
checkFocus elections = do
  let at slot n = (point n){pointSlotNo = slot}
      entries =
        [ (ElectionId slot (KeyHash (UnsafeHash (SBS.replicate 28 issuer))), kind (pointEbHash (at slot n)))
        | (issuer, (slot, n, certified)) <- zip [0 ..] elections
        , let kind = if certified then CertifiedFocus else AnnouncedFocus
        ]
      candidates = [at slot n | slot <- [1, 2, 89, 90, 97, 100], n <- [0 .. 3]]
      out =
        (missing [])
          { ebState = Map.fromList [(p, MkEbState SNothing NoBody) | p <- candidates]
          , elFocus = Map.fromList entries
          }
      book = PeerOffers (Map.fromList [(p, (1000, SNothing)) | p <- candidates]) Map.empty
      (certs, recent, old) =
        fetchPriorityTiers
          (Just (100, 10))
          [(p, f, L.Body p) | p <- Map.keys (ebState out), SJust f <- [pointFocus p out]]
  rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxBodiesPerPeer = 24}
  client <- open rt 0
  _ <- plan rt (Map.singleton 0 book) out
  actual <- works client
  pure $ actual QC.=== (certs ++ recent ++ old)

tests :: TestTree
tests =
  testGroup
    "progressive assignment"
    [ QC.testProperty "mixed dispatch, discards, stalls, replies and disconnects preserve job counts" $
        QC.forAllShrink
          ( QC.vectorOf
              48
              ((,) <$> QC.chooseInt (0, 3) <*> QC.elements [Send, Send, Drop, Reply, Reply, Timeout, Restart])
          )
          (QC.shrinkList (const []))
          (QC.ioProperty . checkSequence)
    , QC.testProperty "bulk focus lookup agrees with pointFocus, including ties and certificates" $
        QC.forAllShrink
          (QC.listOf ((,,) <$> QC.elements [1, 2, 89, 90, 97, 100] <*> QC.choose (0, 4) <*> QC.arbitrary))
          (QC.shrinkList (const []))
          (QC.ioProperty . checkFocus)
    , testCase "first closure time survives a later body, repeats and a certificate" $ do
        let body = MkPeerOffer SNothing (OfferedBody 1000)
            txs = MkPeerOffer SNothing OfferedClosure
            cert = MkPeerOffer (SJust maxBound) (OfferedBodyAndClosure 1000)
            p = point 1
            add old (t, o) = maybe old id (recordOfferAt (Time t) p o old)
            note = foldl add emptyPeerOffers
            bodies bounds = Map.singleton p (1000, bounds)
        note [(0, body)] @?= PeerOffers (bodies SNothing) Map.empty
        note [(0, body), (1, txs), (2, cert), (3, body)]
          @?= PeerOffers (bodies (SJust maxBound)) (Map.singleton p (Time 1))
        note [(0, txs), (1, body), (2, txs)] @?= PeerOffers (bodies SNothing) (Map.singleton p (Time 0))
        recordOfferAt (Time 2) p body (note [(1, cert)]) @?= Nothing
    , testCase "pruning drops both halves strictly before the immutable slot" $ do
        let book slots = offers [(0, Time 0)] slots Map.! 0
        prunePeerOffers 2 (book [1, 2, 3]) @?= book [2, 3]
    , testCase "a body offer cannot serve TXs and a closure offer cannot serve a body" $ do
        rt <- new
        a <- open rt 0
        let wrong = PeerOffers (Map.singleton (point 1) (1000, SNothing)) (Map.singleton (point 2) (Time 0))
        void (plan rt (Map.singleton 0 wrong) (closure 1 [1000] (missing [1, 2])))
        works a >>= (@?= [])
    , testCase "find the sole useful body and closure peers among offers for completed points" $ do
        rt <- new
        peers <- mapM (open rt) [0, 1, 2]
        let book bs cs =
              PeerOffers
                (Map.fromList [(point n, (1000, SNothing)) | n <- bs])
                (Map.fromList [(point n, Time 0) | n <- cs])
            os =
              Map.fromList
                [ (0, book [1, 2] [1, 3])
                , (1, book [1, 3] [1])
                , (2, book [1] [1, 2])
                ]
            out = closure 1 [] (closure 2 [5000] (missing [1, 2, 3]))
        void (plan rt os out)
        mapM works peers >>= (@?= [[], [L.Body (point 3)], [L.Job (point 2) 0]])
    , testCase "only one healthy source per body and job, even on a repeated pass" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        let os = offers [(0, Time 2), (1, Time 1)] [1, 2]
        out <- plan rt os (closure 1 [123] (missing [1, 2]))
        void (plan rt os out)
        works a >>= (@?= [L.Body (point 2)])
        works b >>= (@?= [L.Job (point 1) 0])
    , testCase "saturate 25 independent peers with 14 consecutive reservations each" $ do
        rt <- new
        let peers = [0 .. 24]
            slot p = fromIntegral p + 1
            slots = map slot peers
            os = Map.unions [offers [(p, Time 0)] [slot p] | p <- peers]
            sizes = replicate 26 10000 ++ [2144]
            out = foldr (`closure` sizes) (missing slots) slots
        mapM_ (open rt) peers
        out' <- plan rt os out
        void (plan rt os out')
        st <- readTVarIO (R.runtimeFacts rt)
        Map.size (L.leases (R.ledger st)) @?= 350
        forM_ peers $ \p -> do
          L.usage p (R.ledger st) @?= L.Usage 262144 0 14
          R.nextOrdinal (R.sessions st Map.! p) @?= 14
    , testCase "ordinary and big-ledger peers use their own TX limits" $ do
        let cfg =
              C.defaultLeiosFetchStaticEnv
                { C.maxRequestedBytesSizePerPeer = 32768
                , C.maxRequestedBytesSizePerBigLedgerPeer = 65536
                }
        rt <- R.newRuntime cfg
        _ <- open rt 0
        _ <- atomically $ R.openClient rt 1 True (pure Nothing)
        let pool = closure 1 (replicate 7 16000) (missing [1])
        void (plan rt (offers [(0, Time 0), (1, Time 1)] [1]) pool)
        st <- readTVarIO (R.runtimeFacts rt)
        L.usage 0 (R.ledger st) @?= L.Usage 32000 0 2
        L.usage 1 (R.ledger st) @?= L.Usage 64000 0 4
    , testCase "a closure offered while the peer's body is in preparation remains usable" $ do
        rt <- new
        a <- open rt 0
        let p = point 1
            body = PeerOffers (Map.singleton p (1000, SNothing)) Map.empty
            closureOffer = MkPeerOffer SNothing OfferedClosure
        out <- plan rt (Map.singleton 0 body) (missing [1])
        cmd <- atomically $ R.takeRequest a
        atomically (R.commitRequest a cmd True) >>= (@?= True)
        atomically $ do
          R.observeSend a (Time 0)
          R.completeWire a False
          _ <- R.claimBody rt p
          R.finishHandler a (R.commandKey cmd) (Time 0)
        withClosure <-
          maybe (assertFailure "discarded a new offer") pure $
            recordOfferAt (Time 0) p closureOffer body
        let assign = plan rt (Map.singleton 0 withClosure)
        void (assign out)
        works a >>= (@?= [])
        atomically $ R.releaseBody rt p
        void (assign (closure 1 [1000] out))
        works a >>= (@?= [L.Job p 0])
    , testCase "a withheld or completed closure consumes no credit" $ do
        rt <- new
        a <- open rt 0
        let out = closure 1 [123] $ closure 2 [] (missing [1, 2, 3])
        void (plan rt (offers [(0, Time 0)] [2]) out)
        works a >>= (@?= [])
    , testCase "oldest certified bodies win the last two body slots" $ do
        rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxBodiesPerPeer = 2}
        a <- open rt 0
        let slots = [1, 2, 90, 95]
            out = focus True (point 2) $ focus True (point 1) (missing slots)
        void (plan rt (offers [(0, Time 0)] slots) out)
        works a >>= (@?= [L.Body (point 1), L.Body (point 2)])
    , testCase "a certified closure takes priority, TX pressure still leaves body slots" $ do
        rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxRequestedBytesSizePerPeer = 32768}
        a <- open rt 0
        let slots = [1, 95, 96]
            out = closure 1 [32768] $ closure 95 [1024] $ focus True (point 1) (missing slots)
        void (plan rt (offers [(0, Time 0)] slots) out)
        works a >>= (@?= [L.Job (point 1) 0, L.Body (point 96)])
    , testCase "body pressure leaves TX credit, a job larger than the target stays whole" $ do
        rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxBodiesPerPeer = 1}
        a <- open rt 0
        let slots = [90, 91, 92]
        void (plan rt (offers [(0, Time 0)] slots) (closure 92 [23000, 12000, 8000] (missing slots)))
        reqs <- commands a
        length reqs @?= 3
        let jobs = [i | r <- reqs, L.Job _ i <- [R.workOf r]]
        IntSet.fromList jobs @?= IntSet.fromList [0, 1]
        st <- readTVarIO (R.runtimeFacts rt)
        L.usage 0 (R.ledger st) @?= L.Usage 43000 1 3
    , testCase "one TX penalty, two different hedge causes, one recovery" $ do
        rt <- new
        a <- open rt 0
        _ <- open rt 1
        let os = offers [(0, Time 0), (1, Time 1)] [1, 2]
            assign at = assignRequestsObserved rt at (const (Right maxBound)) Nothing os
            send = atomically $ do
              cmd <- R.takeRequest a
              ok <- R.commitRequest a cmd True
              if ok then pure () else throwSTM (userError "unexpected discard")
              A.observeSend a (Time 1)
            expire = atomically $ A.expireHeads rt (Time 3) (const True)
        (out, admissions) <- assign (Time 1) (closure 1 [1000] (closure 2 [1000] (missing [1, 2])))
        let chosen = SJust (FetchSelection (Time 1) P.zeroScore (SJust (Time 0)))
        [ (p, fetchOrdinal req, fetchTxBytes used, selected)
          | A.Detail (L.AttemptKey p _ _) (FetchAdmitted req _ _ used selected) <- admissions
          ]
          @?= [(0, 0, 1000, chosen), (0, 1, 2000, chosen)]
        sent <- (++) <$> send <*> send
        [fetchOrdinal req | A.Detail _ (FetchHeadActivated req _ _ _) <- sent] @?= [0]
        expired <- expire
        [fetchOrdinal req | A.Routine _ (FetchPenaltyCharged req _ _ _ _) <- expired] @?= [0]
        [fetchOrdinal req | A.Detail _ (FetchTransition req FetchSoftExpired _ _) <- expired] @?= [0]
        expire >>= (@?= 0) . length
        (_, hedges) <- assign (Time 3) out
        [(p, cause) | A.Routine (L.AttemptKey p _ _) (FetchHedgeOpened _ cause) <- hedges]
          @?= [(1, FetchOwnHeadExpiry), (1, FetchBlockedFollower)]
        recovered <- atomically $ A.completeWire a False (Time 4) (Time 4)
        [b | A.Routine _ (FetchUpstreamChanged b) <- expired ++ recovered] @?= [True, False]
    , testCase "trace pressure changes once per pass and retain usage across demotion" $ do
        rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxBodiesPerPeer = 1}
        a <- open rt 0
        let pressure offersForPass = do
              (_, events) <-
                assignRequestsObserved rt (Time 0) (const (Right maxBound)) Nothing offersForPass (missing [1, 2])
              pure [limits | A.Detail _ (FetchPressureChanged limits _) <- events]
            os = offers [(0, Time 0)] [1, 2]
        pressure os >>= (@?= [[FetchBodyCount]])
        pressure os >>= (@?= [])
        pressure Map.empty >>= (@?= [[]])
        atomically (R.closeClient a) >>= (@?= True)
        _ <- open rt 0
        closed <- atomically (A.invocationClosed a False)
        [ (i, fetchBodies used) | A.Routine (L.AttemptKey _ i _) (FetchInvocationClosed used False) <- closed
          ]
          @?= [(R.clientInvocation a, 1)]
    , testCase "after a stall, use a second source, then a third only if both stall" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        c <- open rt 2
        let os = offers [(0, Time 0), (1, Time 0), (2, Time 0)] [1]
            dispatch peer t = do
              ok <- atomically $ do
                cmd <- R.takeRequest peer
                result <- R.commitRequest peer cmd True
                R.observeSend peer (Time t)
                pure result
              assertBool "dispatch" ok
            expire t = atomically $ modifyTVar (R.runtimeFacts rt) (R.expireHeads (Time t) (const True))
        out <- plan rt os (closure 1 [1000] (missing [1]))
        dispatch a 0
        expire 2
        out' <- plan rt os out
        dispatch b 2
        void (plan rt os out')
        works c >>= (@?= [])
        expire 4
        void (plan rt os out')
        works c >>= (@?= [L.Job (point 1) 0])
    , testCase "discarding an unsent TX hedge on recovery preserves the original pick" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        let os = offers [(0, Time 0), (1, Time 1)] [1]
        out <- plan rt os (closure 1 [1000] (missing [1]))
        cmd <- atomically $ R.takeRequest a
        atomically (R.commitRequest a cmd True) >>= (@?= True)
        atomically $ do
          R.observeSend a (Time 0)
          modifyTVar (R.runtimeFacts rt) (R.expireHeads (Time 2) (const True))
        out' <- plan rt os out
        hedge <- atomically $ R.takeRequest b
        atomically $ R.completeWire a False
        atomically (R.commitRequest b hedge True) >>= (@?= False)
        case R.commandRequest hedge of
          LeiosBlockTxsRequest txs -> do
            let undone = unpickTxRequest 1 txs out'
            requestedJobsPerPeer undone @?= requestedJobsPerPeer out
            ebState undone @?= ebState out
          _ -> assertFailure "expected a TX hedge"
        st <- readTVarIO (R.runtimeFacts rt)
        L.usage 0 (R.ledger st) @?= L.Usage 1000 0 1
        L.usage 1 (R.ledger st) @?= L.Usage 0 0 0
    , testCase "if the next job does not fit, defer smaller jobs until it has a source" $ do
        rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxRequestedBytesSizePerPeer = 32768}
        a <- open rt 0
        b <- open rt 1
        let slots = [90, 91, 92]
            os = offers [(0, Time 0), (1, Time 1)] slots
            out = closure 90 [20000] $ closure 91 [15000] $ closure 92 [1024] (missing slots)
        atomically $ W.awaitReadiness (R.runtimeReady rt)
        void (plan rt os out)
        works a >>= (@?= [L.Job (point 90) 0])
        works b >>= (@?= [L.Job (point 91) 0, L.Job (point 92) 0])
        ready <- atomically $ (True <$ W.awaitReadiness (R.runtimeReady rt)) `orElse` pure False
        assertBool "revisit remaining credit" ready
    , testCase "a TX stall demotes only closure traffic until the penalty ages" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        let os = offers [(0, Time 0), (1, Time 1)]
            at now = assignRequests rt (Time now) (const (Right maxBound)) Nothing
        _ <- plan rt (os [1]) (closure 1 [1000] (missing [1]))
        cmd <- atomically $ R.takeRequest a
        atomically (R.commitRequest a cmd True) >>= (@?= True)
        atomically $ do
          R.observeSend a (Time 0)
          modifyTVar (R.runtimeFacts rt) (R.expireHeads (Time 2) (const True))
          modifyTVar (R.runtimeFacts rt) (R.expireHeads (Time 3) (const True))
          R.completeWire a False
          R.finishHandler a (R.commandKey cmd) (Time 3)
        st <- readTVarIO (R.runtimeFacts rt)
        P.scoreValue (P.effectiveScore (Time 2) (R.closurePenalty (R.sessions st Map.! 0))) @?= 1
        void (at 4 (os [2, 3]) (closure 2 [1] (missing [2, 3])))
        works a >>= (@?= [L.Body (point 3)])
        works b >>= (@?= [L.Job (point 2) 0])
        void (at 5 (offers [(0, Time 0)] [4]) (closure 4 [1] (missing [4])))
        works a >>= (@?= [L.Job (point 4) 0])
        void (at 602 (os [5]) (closure 5 [1] (missing [5])))
        works a >>= (@?= [L.Job (point 5) 0])
    , testCase "body stalls and obsolete TXs block the peer without penalizing it" $
        forM_ [False, True] $ \isBody -> do
          rt <- new
          a <- open rt 0
          let out = if isBody then missing [1] else closure 1 [123] (missing [1])
          void (plan rt (offers [(0, Time 0)] [1]) out)
          cmd <- atomically $ R.takeRequest a
          atomically (R.commitRequest a cmd True) >>= (@?= True)
          atomically $ do
            R.observeSend a (Time 0)
            modifyTVar (R.runtimeFacts rt) (R.expireHeads (Time 2) (const isBody))
          st <- readTVarIO (R.runtimeFacts rt)
          let session = R.sessions st Map.! 0
          R.blocked session @?= True
          R.closurePenalty session @?= P.emptyPenalty
    , testCase "an individually impossible job cannot block other work" $
        forM_ [32769, 500001] $ \size -> do
          rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxRequestedBytesSizePerPeer = 32768}
          a <- open rt 0
          let slots = [90, 91]
          void (plan rt (offers [(0, Time 0)] slots) (closure 90 [size] $ closure 91 [1024] (missing slots)))
          works a >>= (@?= [L.Job (point 91) 0])
    ]

data Step = Send | Drop | Reply | Timeout | Restart
  deriving (Eq, Show)

-- | The oracle is just the list of requests still in the client queues
-- or handed to the wire. Include redundant copies after one peer wins.
checkSequence :: [(Int, Step)] -> Assertion
checkSequence steps = do
  rt <- R.newRuntime C.defaultLeiosFetchStaticEnv{C.maxRequestedBytesSizePerPeer = 32768}
  clients <- traverse (open rt) (Map.fromList [(p, p) | p <- peers])
  loop rt (Time 0) clients Map.empty initial steps
 where
  peers = [0 .. 3]
  slots = [90 .. 93]
  os = offers [(p, Time 0) | p <- peers] slots
  initial = foldr (`closure` replicate 5 12000) (missing slots) slots

  loop ::
    RT ->
    Time ->
    Map.Map Int Client ->
    Map.Map Int [R.Command Int] ->
    LeiosOutstanding Int ->
    [(Int, Step)] ->
    Assertion
  loop rt now clients sent before rest = do
    old <- readTVarIO (R.runtimeFacts rt)
    after <- assignRequests rt now (const (Right maxBound)) Nothing os before
    st <- readTVarIO (R.runtimeFacts rt)
    -- One extra copy at most, and only if every prior owner is stuck.
    let added = Map.difference (L.leases (R.ledger st)) (L.leases (R.ledger old))
        newWork = map L.leaseWork (Map.elems added)
    length newWork @?= Map.size (Map.fromList [(w, ()) | w <- newWork])
    forM_ newWork $ \work ->
      forM_ (L.ownersOf work (R.ledger old)) $ \owner ->
        R.blocked (R.sessions old Map.! owner) @?= True
    queued <- atomically $ forM clients $ \client -> do
      let q = R.clientQueue client
      cmds <- flushTQueue q
      mapM_ (writeTQueue q) cmds
      pure cmds
    let allRequests = [(p, cmd) | (p, cmds) <- Map.toList (Map.unionWith (++) sent queued), cmd <- cmds]
        expected =
          Map.fromListWith
            (Map.unionWith NEIntSet.union)
            [ (p, Map.singleton pt (NEIntSet.singleton jid))
            | (p, cmd) <- allRequests
            , L.Job pt jid <- [R.workOf (R.commandRequest cmd)]
            ]
    requestedJobsPerPeer after @?= expected
    L.leases (R.ledger st)
      @?= Map.fromList
        [(R.commandKey cmd, L.Lease (R.workOf (R.commandRequest cmd)) 12000) | (_, cmd) <- allRequests]
    forM_ (Map.toList (ebState after)) $ \(pt, MkEbState _ progress) -> case progress of
      NoBody -> assertFailure "body disappeared"
      BodyAcquired pool -> do
        Jobs.hasExactReverseIndex pool @?= True
        let holders jid =
              [ p
              | (p, byPoint) <- Map.toList expected
              , Just ids <- [Map.lookup pt byPoint]
              , NEIntSet.member jid ids
              ]
        forM_ (IntMap.toList (Jobs.jobMultiplicities pool)) $ \(jid, n) ->
          n @?= length (holders jid)
    case rest of
      [] -> pure ()
      (p, step) : more -> do
        let c = clients Map.! p
            again cs ss out = loop rt now cs ss out more
        case step of
          Restart -> do
            atomically (R.closeClient c) >>= (@?= True)
            c' <- open rt p
            again (Map.insert p c' clients) (Map.delete p sent) (removePeerFromOutstanding p after)
          Timeout -> do
            let later = addTime 2 now
            atomically $ modifyTVar (R.runtimeFacts rt) (R.expireHeads later (`workStillNeeded` after))
            loop rt later clients sent after more
          Reply -> case Map.findWithDefault [] p sent of
            [] -> again clients sent after
            cmd : cmds -> do
              atomically $ do
                R.completeWire c False
                R.finishHandler c (R.commandKey cmd) now
              case R.commandRequest cmd of
                LeiosBlockTxsRequest txs ->
                  again clients (Map.insert p cmds sent) (completeTxRequest p txs after)
                _ -> assertFailure "unexpected body request"
          _ -> do
            popped <- atomically $ (Just <$> R.takeRequest c) `orElse` pure Nothing
            case popped of
              Nothing -> again clients sent after
              Just cmd -> do
                ok <-
                  atomically $
                    R.commitRequest c cmd (step == Send && workStillNeeded (R.workOf (R.commandRequest cmd)) after)
                if ok
                  then do
                    atomically $ R.observeSend c now
                    again clients (Map.insertWith (flip (++)) p [cmd] sent) after
                  else case R.commandRequest cmd of
                    LeiosBlockTxsRequest txs -> again clients sent (unpickTxRequest p txs after)
                    _ -> assertFailure "unexpected body request"
