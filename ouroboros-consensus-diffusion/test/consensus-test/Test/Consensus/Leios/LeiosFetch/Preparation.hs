{-# LANGUAGE ScopedTypeVariables #-}

module Test.Consensus.Leios.LeiosFetch.Preparation (tests) where

import qualified Control.Concurrent.Class.MonadSTM.Strict as Strict
import Control.Monad (forM_, unless, void)
import Control.Monad.IOSim (IOSim, runSimOrThrow)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Ouroboros.Consensus.Leios.Types
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import Ouroboros.Consensus.Util.IOLike
import Test.Consensus.Leios.LeiosFetch.Replies (fixture, newContext)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Util.Orphans.IOLike ()

tests :: TestTree
tests =
  testGroup
    "body preparation"
    [ testCase "two active, two queued, a blocked submitter can be cancelled" $
        runSimOrThrow bounded @?= (4, False, True)
    , testCase "a valid reply outlives the connection, even after a false size claim" $
        runSimOrThrow accepted @?= (True, True, True)
    , testCase "a hash mismatch never reaches the workers" $
        runSimOrThrow invalid @?= True
    , testCase "a queued body is ignored if its point was pruned" $
        runSimOrThrow pruned @?= True
    , testCase "a worker failure releases its claim and propagates" $
        runSimOrThrow workerFailure @?= (True, True)
    ]

bounded :: IOSim s (Int, Bool, Bool)
bounded = do
  rt <- R.newRuntime defaultLeiosFetchStaticEnv
  (submit, worker) <- newBodyQueue rt
  let (p, _, _) = fixture
      at n = p{pointSlotNo = n}
  active <- uncheckedNewTVarM (0 :: Int)
  gate <- uncheckedNewTVarM False
  let block = do
        atomically $ modifyTVar active (+ 1)
        atomically $ readTVar gate >>= check
      waiting = R.pendingBodies <$> readTVar (R.runtimeFacts rt)
  withAsync worker $ \a -> withAsync worker $ \b -> do
    link a
    link b
    forM_ [1, 2] $ \n -> void (submit (at n) block)
    atomically $ readTVar active >>= check . (== 2)
    forM_ [3, 4] $ \n -> void (submit (at n) block)
    occupied <- Set.size <$> atomically waiting
    duplicate <- submit (at 3) (fail "duplicate ran")
    withAsync (submit (at 5) (fail "cancelled submission ran")) $ \fifth -> do
      threadDelay 0.1
      poll fifth >>= maybe (pure ()) (const (fail "overfilled the body queue"))
      cancel fifth
    available <- Set.notMember (at 5) <$> atomically waiting
    atomically $ writeTVar gate True
    atomically $ waiting >>= check . Set.null
    pure (occupied, duplicate, available)

accepted :: IOSim s (Bool, Bool, Bool)
accepted = do
  (ctx, notes) <- newContext
  let rt = lfcRuntime ctx
      (p, eb, _) = fixture
  (submit, worker) <- newBodyQueue rt
  _ <- atomically $ R.openClient rt 0 False (pure Nothing)
  result <-
    try $
      processLeiosBlock
        ctx{lfcSubmitBody = submit}
        0
        (MkLeiosBlockRequest p (encodeEndorserBlockSize eb + 1) maxBound)
        (serialiseEndorserBlock eb)
  atomically $ R.closePeer rt 0
  held <- not . R.workEligible (L.Body p) <$> readTVarIO (R.runtimeFacts rt)
  before <- Strict.readTVarIO notes
  unless (null before) (fail "notified before the body write")
  withAsync worker $ \child -> do
    link child
    atomically $ readTVar (R.runtimeFacts rt) >>= check . Set.null . R.pendingBodies
    after <- Strict.readTVarIO notes
    out <- readMVar (lfcOutstanding ctx)
    let wrongSize = case result of Left ExnLeiosBlockWrongSize{} -> True; _ -> False
    pure (wrongSize, held, length after == 1 && not (workStillNeeded (L.Body p) out))

invalid :: IOSim s Bool
invalid = do
  (ctx, _) <- newContext
  let (p, _, _) = fixture
  (submit, _) <- newBodyQueue (lfcRuntime ctx)
  result <-
    try $
      processLeiosBlock
        ctx{lfcSubmitBody = submit}
        0
        (MkLeiosBlockRequest p 1 maxBound)
        (serialiseEndorserBlock (mkEndorserBlock []))
  st <- readTVarIO (R.runtimeFacts (lfcRuntime ctx))
  pure $ case result of
    Left ExnLeiosBlockWrongHash{} -> Set.null (R.pendingBodies st)
    _ -> False

pruned :: IOSim s Bool
pruned = do
  (ctx, notes) <- newContext
  let rt = lfcRuntime ctx
      (p, eb, _) = fixture
  (submit, worker) <- newBodyQueue rt
  processLeiosBlock
    ctx{lfcSubmitBody = submit}
    0
    (MkLeiosBlockRequest p (encodeEndorserBlockSize eb) maxBound)
    (serialiseEndorserBlock eb)
  modifyMVar_ (lfcOutstanding ctx) $ pure . pruneOutstandingToImmTip (pointSlotNo p + 1)
  withAsync worker $ \child -> do
    link child
    atomically $ readTVar (R.runtimeFacts rt) >>= check . Set.null . R.pendingBodies
    out <- readMVar (lfcOutstanding ctx)
    noNotes <- null <$> Strict.readTVarIO notes
    pure (noNotes && Map.notMember p (ebState out))

workerFailure :: IOSim s (Bool, Bool)
workerFailure = do
  rt <- R.newRuntime defaultLeiosFetchStaticEnv
  (submit, worker) <- newBodyQueue rt
  let (p, _, _) = fixture
  _ <- submit p (throwIO (userError "injected failure"))
  failed <- (False <$ worker) `catch` \(_ :: IOError) -> pure True
  empty <- Set.null . R.pendingBodies <$> readTVarIO (R.runtimeFacts rt)
  pure (failed, empty)
