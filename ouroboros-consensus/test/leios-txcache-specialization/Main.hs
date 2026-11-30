{-# LANGUAGE BangPatterns #-}

module Main (main) where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Exception (evaluate)
import Control.Monad (foldM, forM_, replicateM_, unless)
import Data.Bits (shiftR)
import qualified Data.ByteString.Short as SBS
import Data.Int (Int64)
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Word (Word64)
import GHC.Conc (getAllocationCounter)
import OpaqueCaller (makeFast, makeSlow)
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16)
import Ouroboros.Consensus.Leios.TxCache.API
import Ouroboros.Consensus.Leios.Types
import System.Mem (performGC)

type Cache = LeiosTxCache IO () VersionWord16 PackedEndorserBlock

main :: IO ()
main = do
  let txs = [txhOf i | i <- [0 .. count - 1]]
      body = packEndorserBlock $ mkEndorserBlock [(tx, 0) | tx <- txs]
      point = MkLeiosPoint (SlotNo 1) (ebhOf 1)
  slow <- makeSlow 12 11 17 :: IO Cache
  fast <- makeFast 12 11 17 :: IO Cache
  forM_ [slow, fast] $ \h -> do
    _ <- insertBody h point body
    _ <- insertLandedTxs h point [MkLandedTx off tx 0 (TxInserted ()) | (off, tx) <- zip [0 ..] txs]
    work h txs -- Warm both paths and force the inputs outside the measurement.
  slowBytes <- measure (work slow txs)
  fastBytes <- measure (work fast txs)
  putStrLn $ "generic IO: " <> show slowBytes <> "; selected IO: " <> show fastBytes
  -- A deliberately loose allocation comparison, not a timing claim. If the
  -- IO branch captures the generic dictionary, the counts become equal.
  unless (fastBytes * 20 < slowBytes * 19) $
    fail "the selected IO implementation did not save at least 5% of allocations"

measure :: IO () -> IO Int64
measure action = do
  performGC
  before <- getAllocationCounter
  replicateM_ 32 action
  after <- getAllocationCounter
  evaluate (before - after)

work :: Cache -> [TxHash] -> IO ()
{-# NOINLINE work #-}
work h txs = do
  n <- withLookupTx h $ \look ->
    foldM
      ( \ !acc tx -> do
          state <- look tx
          pure $! case state of
            SNothing -> acc
            SJust _ -> acc + 1
      )
      (0 :: Int)
      txs
  unless (n == count) $ fail "incorrect lookup count"

count :: Int
count = 1024

txhOf :: Int -> TxHash
txhOf n = UnsafeHash $ SBS.pack [fromIntegral (n `shiftR` (8 * i)) | i <- [0 .. 31]]

ebhOf :: Word64 -> EndorserBlockHash
ebhOf n = UnsafeHash $ SBS.pack [fromIntegral (n `shiftR` (8 * i)) | i <- [0 .. 31]]
