module Test.Consensus.Leios.LeiosFetch.Runtime (tests) where

import Cardano.Slotting.Slot (SlotNo (..))
import Control.Monad (void)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Ouroboros.Consensus.Leios.Types (LeiosPoint (..), endorserBlockHash, mkEndorserBlock)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Request
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Timing as T
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Util.IOLike
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

type RT = R.Runtime IO Int
type Client = R.Client IO Int

point :: Word64 -> LeiosPoint
point n = MkLeiosPoint (SlotNo n) (endorserBlockHash (mkEndorserBlock []))

request :: Word64 -> LeiosFetchRequest
request n = LeiosBlockRequest (MkLeiosBlockRequest (point n) 1000 maxBound)

new :: IO RT
new = R.newRuntime defaultLeiosFetchStaticEnv

open :: RT -> Int -> IO Client
open rt peer = atomically $ R.openClient rt peer False (pure (Just (T.RttObservation 0.1 (Time 0))))

queue :: Client -> Word64 -> IO (L.AttemptKey Int)
queue client n =
  atomically (R.enqueueRequest client (Time 0) (request n)) >>= either (assertFailure . show) pure

dispatch :: Client -> IO ()
dispatch client = do
  ok <- atomically $ do
    command <- R.takeRequest client
    R.commitRequest client command True
  assertBool "dispatch" ok

send :: Client -> Word64 -> IO (L.AttemptKey Int)
send client n = do
  key <- queue client n
  dispatch client
  atomically $ R.observeSend client (Time 0)
  pure key

expire :: RT -> Time -> IO ()
expire rt now = atomically $ modifyTVar (R.runtimeFacts rt) (R.expireHeads now (const True))

deadline :: RT -> IO (Maybe Time)
deadline rt = R.nextDeadline <$> readTVarIO (R.runtimeFacts rt)

blocked :: Client -> IO Bool
blocked client = do
  st <- readTVarIO (R.runtimeFacts (R.clientRuntime client))
  pure (R.blocked (R.sessions st Map.! R.clientPeer client))

ineligible :: Client -> Word64 -> Assertion
ineligible client n = do
  r <- atomically $ R.enqueueRequest client (Time 0) (request n)
  r @?= Left R.WorkIneligible

tests :: TestTree
tests =
  testGroup
    "request FIFO"
    [ testCase "reserve immediately, arm only on send return, expire once" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        void (queue a 0)
        ineligible b 0
        dispatch a
        deadline rt >>= (@?= Nothing)
        atomically $ R.observeSend a (Time 0)
        deadline rt >>= (@?= Just (Time 0.3))
        expire rt (Time 0.299999)
        ineligible b 0
        expire rt (Time 0.3)
        blocked a >>= (@?= True)
        deadline rt >>= (@?= Nothing)
        atomically (R.enqueueRequest a (Time 0.3) (request 1)) >>= (@?= Left R.SourceBlocked)
        void (queue b 0)
        c <- open rt 2
        ineligible c 0
    , testCase "a stalled head strands followers, recovery protects them again" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        c <- open rt 2
        key <- send a 0
        void (send a 1)
        void (queue a 2)
        expire rt (Time 1)
        void (send b 1)
        ineligible c 1
        expire rt (Time 2)
        atomically $ R.completeWire a False
        ineligible c 1
        ineligible c 2
        expire rt (Time 10)
        blocked a >>= (@?= False)
        atomically $ R.finishHandler a key (Time 10)
        deadline rt >>= (@?= Just (Time 10.15))
        expire rt (Time 10.15)
        void (queue c 1)
    , testCase "discard an unsent hedge on recovery and allow another after a second stall" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        first <- send a 0
        void (send a 1)
        expire rt (Time 1)
        void (queue b 1)
        atomically $ R.completeWire a False >> R.finishHandler a first (Time 1)
        hedge <- atomically $ R.takeRequest b
        atomically (R.commitRequest b hedge True) >>= (@?= False)
        st <- readTVarIO (R.runtimeFacts rt)
        L.copies (L.Body (point 1)) (R.ledger st) @?= 1
        L.usage 1 (R.ledger st) @?= L.Usage 0 0 0
        ineligible b 1
        deadline rt >>= (@?= Just (Time 1.15))
        expire rt (Time 1.149)
        ineligible b 1
        expire rt (Time 1.15)
        void (queue b 1)
        dispatch b
    , testCase "of two queued copies only the first to check is discarded" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        first <- send a 0
        void (queue a 1)
        expire rt (Time 1)
        void (queue b 1)
        atomically $ R.completeWire a False >> R.finishHandler a first (Time 1)
        older <- atomically $ R.takeRequest a
        atomically (R.commitRequest a older True) >>= (@?= False)
        dispatch b
        st <- readTVarIO (R.runtimeFacts rt)
        L.copies (L.Body (point 1)) (R.ledger st) @?= 1
    , testCase "a fast reply can finish before the send returns" $ do
        rt <- new
        a <- open rt 0
        key <- queue a 0
        dispatch a
        atomically $ do
          R.completeWire a False
          R.finishHandler a key (Time 0.1)
          W.awaitReadiness (R.runtimeReady rt)
        events <- atomically (A.observeSend a (Time 0.2))
        case events of
          [A.Detail actual (FetchTransition _ FetchSendReturned at _)] -> (actual, at) @?= (key, Time 0.2)
          _ -> assertFailure "expected a send return with no spurious activation"
        atomically ((True <$ W.awaitReadiness (R.runtimeReady rt)) `orElse` pure False) >>= (@?= False)
        deadline rt >>= (@?= Nothing)
        st <- readTVarIO (R.runtimeFacts rt)
        R.ledger st @?= L.emptyLedger
        void (send a 1)
        deadline rt >>= (@?= Just (Time 0.3))
    , testCase "protect a buffered follower across handler return, never renew its clock" $ do
        rt <- new
        a <- open rt 0
        key <- send a 0
        void (send a 1)
        atomically $ do
          R.completeWire a True
          R.finishHandler a key (Time 1)
        deadline rt >>= (@?= Nothing)
        expire rt (Time 2)
        blocked a >>= (@?= False)
        atomically $ R.decoding a False
        deadline rt >>= (@?= Just (Time 1.15))
        atomically $ R.decoding a True
        expire rt (Time 3)
        blocked a >>= (@?= False)
        atomically $ R.decoding a False
        expire rt (Time 3)
        blocked a >>= (@?= True)
    , testCase "discard a hedge during reply handling and retry if the job remains unfinished" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        key <- send a 0
        expire rt (Time 1)
        void (queue b 0)
        cmd <- atomically $ R.takeRequest b
        atomically $ R.completeWire a False
        atomically (R.commitRequest b cmd True) >>= (@?= False)
        expire rt (Time 100)
        ineligible b 0
        atomically $ R.finishHandler a key (Time 100)
        void (queue b 0)
    , testCase "a validated local copy suppresses both planning and queued dispatch" $ do
        rt <- new
        a <- open rt 0
        b <- open rt 1
        c <- open rt 2
        void (send a 0)
        expire rt (Time 1)
        void (queue b 0)
        cmd <- atomically $ R.takeRequest b
        atomically (R.claimBody rt (point 0)) >>= (@?= True)
        atomically (R.claimBody rt (point 0)) >>= (@?= False)
        atomically (R.commitRequest b cmd True) >>= (@?= False)
        atomically (R.closeClient a) >>= (@?= True)
        ineligible c 0
        st <- readTVarIO (R.runtimeFacts rt)
        R.ledger st @?= L.emptyLedger
        atomically $ R.releaseBody rt (point 0)
        void (queue c 0)
    , testCase "only the first close reports the released credit" $
        mapM_ checkClose [False, True]
    , testCase "a late callback cannot touch a replacement invocation" $ do
        rt <- new
        a <- open rt 0
        key <- send a 0
        atomically (R.closeClient a) >>= (@?= True)
        b <- open rt 0
        void (send b 0)
        atomically $ do
          R.decoding a True
          R.completeWire a True
          R.finishHandler a key (Time 2)
          R.observeSend a (Time 3)
        atomically (R.closeClient a) >>= (@?= False)
        deadline rt >>= (@?= Just (Time 0.3))
        st <- readTVarIO (R.runtimeFacts rt)
        L.copies (L.Body (point 0)) (R.ledger st) @?= 1
    ]

checkClose :: Bool -> Assertion
checkClose driverFirst = do
  rt <- new
  a <- open rt 0
  void (send a 0)
  let driver = atomically (A.invocationClosed a True)
      unregister = atomically (A.registrationRemoved rt 0 <* R.closePeer rt 0)
  events <- if driverFirst then (++) <$> driver <*> unregister else (++) <$> unregister <*> driver
  case events of
    [A.Routine _ (FetchInvocationClosed used True)] -> (driverFirst, fetchBodies used) @?= (True, 1)
    [A.Routine _ (FetchRegistrationRemoved used)] -> (driverFirst, fetchBodies used) @?= (False, 1)
    _ -> assertFailure "expected a single terminal event"
