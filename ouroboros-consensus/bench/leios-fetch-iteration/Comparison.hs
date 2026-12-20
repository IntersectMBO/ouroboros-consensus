{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -fno-worker-wrapper #-}
module Comparison where

import qualified Fixture as B
import qualified Prototype.Original as Copy
import qualified Prototype.Optimized as Opt
import Control.Monad (forM_, unless, void)
import Control.Tracer (nullTracer)
import qualified Data.Map.Strict as M
import Foreign.StablePtr (newStablePtr, freeStablePtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.IO
import System.Mem (performMajorGC)
import Text.Printf
import Cardano.Slotting.Slot (SlotNo (..))
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel (closureOfferTime)
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision as D
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Util.IOLike

data Mode = Installed | CopiedOriginal | LookupOnly | LookupAndFilter
  deriving (Show, Eq, Enum, Bounded)

prepare :: Int -> Int -> Int -> String -> [String] -> IO B.Fixture
prepare c u refs kind options = do
  let total=c+u
      mode=kind++"-tx4096-times-core"
      flags=["--unfinished",show u,"--unfinished-layout","oldest",
             "--slot-stride","20","--horizon",show ((total-1)*20+2),"14"]++options
      spec=B.parseMixedOptions flags
  initial <- B.makeFixture total 1 25 refs mode 20
  shaped <- B.prepareMixed total 25 refs mode spec initial
  prepared <- if B.steadyOldOffers spec then B.prepareSteadyOld shaped
              else if B.basisBeforeExtra spec then B.prepareBasisBeforeExtra shaped
              else pure shaped
  pure prepared{B.offerTimes=M.empty}

run :: Mode -> B.Fixture -> Int -> IO Int
run Installed f n = B.runCurrentCore f n
run mode f n = do
  let rt=B.runtime f
  due <- atomically (R.nextDeadline <$> readTVar (R.runtimeFacts rt))
  !_ <- evaluate (maybe (0::Int) (\at->at `seq` 1) due)
  _ <- W.waitForWakeup (R.runtimeReady rt) due
  _ <- getMonotonicTime
  let now=Time (100+fromIntegral n/1000000)
  reports <- modifyMVar (B.coreOutstanding f) $ \outstanding -> do
    (offers, timeInputs) <- atomically $ do
      peers <- readTVar (B.corePeers f)
      offers <- traverse (readTVar . B.prOfferVar) peers
      times <- case mode of
        CopiedOriginal -> Left <$> traverse (fmap (M.mapMaybe closureOfferTime) . readTVar . B.prTimeVar) peers
        _ -> Right <$> traverse (readTVar . B.prTimeVar) peers
      pure (offers,times)
    (before,expired,charges,blocked) <- atomically $ do
      before <- readTVar (R.runtimeFacts rt)
      let (expired,charges)=R.expireHeadsObserved now (`D.workStillNeeded` outstanding) before
      writeTVar (R.runtimeFacts rt) expired
      blocked <- A.blockedChanges rt
      pure (before,expired,charges,blocked)
    let !penalties=A.penaltyChanges charges
        !expiries=A.expiryChanges rt now before expired
        transitions=penalties++expiries++blocked
    (updated,admitted) <- case timeInputs of
      Left times -> Copy.assignRequestsObserved rt now (const (Right maxBound)) (B.benchmarkHorizon f) times offers outstanding
      Right times ->
        let lookupTime peer point=M.lookup peer times >>= M.lookup point >>= closureOfferTime
        in Opt.assignRequestsObserved (mode==LookupAndFilter) rt now (const (Right maxBound))
             (B.benchmarkHorizon f) lookupTime offers outstanding
    pure (updated,transitions++admitted)
  A.emitObservations nullTracer nullTracer reports
  evaluate (length reports)

capture f = do
  out <- readMVar (B.coreOutstanding f)
  st <- atomically $ readTVar (R.runtimeFacts (B.runtime f))
  queues <- atomically $ traverse (readTVar . R.queued) (R.sessions st)
  pure (D.ebState out,D.elFocus out,D.outstandingPrunedSlot out,D.requestedJobsPerPeer out,
        D.closureCoverage out,show (D.leiosFetchPrng out),
        L.leases (R.ledger st),M.map (\a->(R.attemptWork a,R.attemptClock a)) (R.attempts st),queues)

checkEquivalence f = do
  B.reset f
  expectedCount <- run Installed f 0
  expected <- capture f
  forM_ [CopiedOriginal,LookupOnly,LookupAndFilter] $ \mode -> do
    B.reset f
    count <- run mode f 0
    actual <- capture f
    unless (count==expectedCount && actual==expected) $ error ("equivalence failed: "++show mode)
  hPutStrLn stderr ("equivalence_passed,points="++show (M.size (D.ebState (B.current f)))++",observations="++show expectedCount)

measure c f mode rep = do
  B.reset f
  performMajorGC
  before <- getRTSStats
  w0 <- getMonotonicTimeNSec
  c0 <- getCPUTime
  !count <- run mode f rep
  c1 <- getCPUTime
  w1 <- getMonotonicTimeNSec
  ended <- getRTSStats
  performMajorGC
  flushed <- getRTSStats
  unless (count==25) $ error "pressure case changed outcome"
  let ms=fromIntegral (w1-w0)/1e6 :: Double
      cpu=fromIntegral (c1-c0)/1e9 :: Double
      gcms=fromIntegral (gc_elapsed_ns ended-gc_elapsed_ns before)/1e6 :: Double
      mib=fromIntegral (allocated_bytes flushed-allocated_bytes before)/1048576 :: Double
  printf "%d,%s,%d,%.6f,%.6f,%.6f,%.6f\n" (c::Int) (show mode) (rep::Int) ms cpu gcms mib

main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let reps=case args of [n]->read n; _->9
      modes=[minBound..maxBound] :: [Mode]
  small <- prepare 1160 1000 4 "saturated" ["--old-offers","steady-pruned"]
  large <- prepare 9000 1000 4 "saturated" ["--old-offers","steady-pruned"]
  fresh <- prepare 10 8 2929 "fresh" []
  bodies <- prepare 2160 4 4 "fresh" ["--unfinished-state","no-body","--unfinished-layout","newest",
      "--unfinished-offers","body-only","--old-offers","completed-before-extra"]
  forM_ [small,large,fresh,bodies] checkEquivalence
  -- Also test a missing closure timestamp on an otherwise offering source.
  atomically $ do
    peers <- readTVar (B.corePeers fresh)
    writeTVar (B.prTimeVar (peers M.! 0)) M.empty
  checkEquivalence fresh
  let groups=[(1160,small),(9000,large)]
  anchor <- newStablePtr groups
  forM_ groups $ \(_,f)->forM_ modes $ \mode->B.reset f >> void (run mode f 0)
  putStrLn "completed,mode,repetition,wall_ms,cpu_ms,gc_wall_ms,allocated_MiB"
  forM_ [1..reps] $ \rep -> do
    let offset=(rep-1) `mod` length modes
        selected=drop offset modes++take offset modes
        ordered=if odd rep then groups else reverse groups
    forM_ ordered $ \(c,f)->forM_ selected $ \mode->measure c f mode rep
  freeStablePtr anchor
