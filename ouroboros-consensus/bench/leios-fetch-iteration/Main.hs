{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -fno-worker-wrapper #-}
module Main where

import qualified Fixture as B
import qualified Comparison as C
import Control.Monad (forM_, unless, void)
import qualified Data.Map.Strict as M
import Foreign.StablePtr (newStablePtr, freeStablePtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.IO
import System.Mem (performMajorGC)
import Text.Printf

data Mode = BeforePR | Installed | CopiedOriginal | LookupOnly | LookupAndFilter
  deriving (Show, Eq, Enum, Bounded)

-- The agreed eleven scenario inputs, preserved from the standalone harness.
scenario :: String -> (Int, String, [String])
scenario label = case label of
  "quiet-basis" -> (2160,"fresh",["--unfinished","0","--old-offers","steady-pruned"])
  "young4-body-arrivals" -> (2164,"fresh",["--unfinished","4","--unfinished-layout","newest",
    "--unfinished-state","no-body","--unfinished-offers","body-only",
    "--old-offers","completed-before-extra","--slot-stride","1","--horizon","2164","14"])
  "old100-no-closure" -> old 2260 100 "fresh" 20 ["--unfinished-state","pending-txs","--unfinished-offers","body-only"]
  "old100-fullcredit" -> old 2260 100 "saturated" 20 []
  "old1000-total2160-fullcredit" -> old 2160 1000 "saturated" 20 []
  "old1000-fullcredit" -> old 3160 1000 "saturated" 20 []
  "old1000-completed9000-fullcredit" -> old 10000 1000 "saturated" 20 []
  "old2160-completed2160-fullcredit" -> old 4320 2160 "saturated" 20 []
  "old2160-completed7840-fullcredit" -> old 10000 2160 "saturated" 20 []
  "grinding-no-closure" -> old 10000 7840 "saturated" 4 ["--unfinished-offers","body-only"]
  "grinding-fullcredit" -> old 10000 7840 "saturated" 4 []
  _ -> error ("unknown scenario: "++label)
 where
  old total u kind stride extra = (total,kind,
    ["--unfinished",show u,"--unfinished-layout","oldest","--old-offers","steady-pruned",
     "--slot-stride",show stride,"--horizon",show ((total-1)*stride+2),"14"]++extra)

prepare label = do
  let (total,kind,flags)=scenario label
      mode=kind++"-tx4096-times-core"
      spec=B.parseMixedOptions flags
  initial <- B.makeFixture total 1 25 4 mode (B.electionStride spec)
  shaped <- B.prepareMixed total 25 4 mode spec initial
  prepared <- if B.basisBeforeExtra spec then B.prepareBasisBeforeExtra shaped
              else if B.steadyOldOffers spec then B.prepareSteadyOld shaped
              else pure shaped
  pure prepared{B.offerTimes=M.empty}

run BeforePR = B.runOldCoreWithCredit True 5000000
run Installed = C.run C.Installed
run CopiedOriginal = C.run C.CopiedOriginal
run LookupOnly = C.run C.LookupOnly
run LookupAndFilter = C.run C.LookupAndFilter

measure label f mode expected rep = do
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
  unless (count==expected) $ error ("outcome changed: "++show mode++", "++show count++" /= "++show expected)
  let ms=fromIntegral (w1-w0)/1e6 :: Double
      cpu=fromIntegral (c1-c0)/1e9 :: Double
      gcms=fromIntegral (gc_elapsed_ns ended-gc_elapsed_ns before)/1e6 :: Double
      mib=fromIntegral (allocated_bytes flushed-allocated_bytes before)/1048576 :: Double
  printf "%s,%s,%d,%.6f,%.6f,%.6f,%.6f,%d\n" label (show mode) (rep::Int) ms cpu gcms mib count

scenarioNames =
  [ "quiet-basis", "young4-body-arrivals", "old100-no-closure", "old100-fullcredit"
  , "old1000-total2160-fullcredit", "old1000-fullcredit", "old1000-completed9000-fullcredit"
  , "old2160-completed2160-fullcredit", "old2160-completed7840-fullcredit"
  , "grinding-no-closure", "grinding-fullcredit"
  ]

-- Fresh admissions and missing timestamp metadata supplement the saturated
-- scenario equivalence checks. These checks are outside every timed interval.
checkAdditional = do
  fresh <- C.prepare 10 8 2929 "fresh" []
  bodies <- C.prepare 2160 4 4 "fresh" ["--unfinished-state","no-body","--unfinished-layout","newest",
      "--unfinished-offers","body-only","--old-offers","completed-before-extra"]
  C.checkEquivalence fresh
  C.checkEquivalence bodies
  B.reset fresh
  B.clearPeerTimes fresh 0
  C.checkEquivalence fresh

main = do
  args <- getArgs
  case args of
    ["--list"] -> mapM_ putStrLn scenarioNames
    ["--check"] -> checkAdditional
    _ -> runScenario args

runScenario args = do
  hSetBuffering stdout LineBuffering
  let (label,reps,rotation)=case args of [s,n,r]->(s,read n,read r); _->error "SCENARIO REPS ROTATION"
      modes=[minBound..maxBound] :: [Mode]
  f <- prepare label
  C.checkEquivalence f
  anchor <- newStablePtr f
  expected <- mapM (\mode->B.reset f >> run mode f 0) modes
  hPutStrLn stderr ("warmup_outcomes,"++show (zip modes expected))
  putStrLn "scenario,mode,repetition,wall_ms,cpu_ms,gc_wall_ms,allocated_MiB,outcome"
  forM_ [1..reps] $ \rep -> do
    let offset=(rotation+rep-2) `mod` length modes
        selected=drop offset (zip modes expected)++take offset (zip modes expected)
    forM_ selected $ \(mode,count)->measure label f mode count rep
  freeStablePtr anchor
