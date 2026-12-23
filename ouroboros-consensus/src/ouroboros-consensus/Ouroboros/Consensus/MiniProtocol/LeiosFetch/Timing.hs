{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NamedFieldPuns #-}

-- | Patience for one FIFO request. Sample the RTT at admission and start
-- transit at send completion. Neither later RTT updates nor incremental
-- input extend the deadline.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Timing
  ( RttObservation (..)
  , RttSource (..)
  , conservativeRttWithSource
  , conservativeRtt
  , initialRounds
  , Snapshot (..)
  , Clock
  , snapshot
  , sent
  , deadline
  , headTiming
  ) where

import Control.Monad.Class.MonadTime.SI (DiffTime, Time, addTime, diffTime)
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config

-- | Original successful KeepAlive observation from this connection.
data RttObservation = RttObservation
  { rawRoundTripTime :: !DiffTime
  , measurementCompletedAt :: !Time
  }
  deriving (Eq, Show, Generic, NoThunks)

-- | Detached provenance for the allowance selected at admission.
data RttSource = KeepAliveSample | MissingRtt | StaleRtt | InvalidRtt
  deriving (Eq, Show, Generic, NoThunks)

-- | Sparse samples get 50% headroom, capped at 500 ms. Invalid, future or
-- older-than-30-second samples use the same bounded fallback.
conservativeRttWithSource :: Time -> Maybe RttObservation -> (DiffTime, RttSource)
conservativeRttWithSource now sample = case sample of
  Nothing -> (0.5, MissingRtt)
  Just RttObservation{rawRoundTripTime, measurementCompletedAt}
    | rawRoundTripTime <= 0 || age < 0 -> (0.5, InvalidRtt)
    | age > 30 -> (0.5, StaleRtt)
    | otherwise -> (min 0.5 (1.5 * rawRoundTripTime), KeepAliveSample)
   where
    age = diffTime now measurementCompletedAt

conservativeRtt :: Time -> Maybe RttObservation -> DiffTime
conservativeRtt now = fst . conservativeRttWithSource now

-- | Smallest positive K for I*(2^K-1) >= B. Input sizes are bounded to
-- Word32; widening the cumulative window to Word64 prevents overflow.
initialRounds :: Word32 -> Word32 -> Either String Word32
initialRounds 0 _ = Left "zero initial window"
initialRounds window bytes = Right (go 1 (fromIntegral window :: Word64))
 where
  go k delivered
    | delivered >= fromIntegral bytes = k
    | otherwise = go (k + 1) (2 * delivered + fromIntegral window)

-- | Immutable admission inputs. Startup competes with transfer patience;
-- it does not add another transfer period or repeated transit allowance.
data Snapshot = Snapshot
  { snapshotRtt :: !DiffTime
  -- ^ Conservative frozen RTT allowance in seconds.
  , snapshotTransfer :: !DiffTime
  -- ^ Actual requested bytes / benchmark rate.
  , snapshotCold :: !DiffTime
  -- ^ Reference-window startup, capped at 500 ms.
  , snapshotRttSource :: !RttSource
  -- ^ Reason for the RTT allowance at admission.
  }
  deriving (Eq, Show, Generic, NoThunks)

snapshot :: LeiosFetchStaticEnv -> Time -> Maybe RttObservation -> Word32 -> Either String Snapshot
snapshot cfg now sample bytes = do
  if minimumServiceRate cfg == 0 then Left "zero service rate" else pure ()
  rounds <- initialRounds 14600 bytes
  let (rtt, source) = conservativeRttWithSource now sample
  pure
    ( Snapshot
        rtt
        (fromRational (8 * fromIntegral bytes / fromIntegral (minimumServiceRate cfg)))
        (min 0.5 (fromIntegral rounds * rtt))
        source
    )

-- | End of the transit allowance, minimum service time and whether the
-- pipeline was busy at send return. Strict fields avoid retaining the FIFO.
data Clock = Clock !Time !DiffTime !Bool
  deriving (Eq, Show, Generic, NoThunks)

sent :: Time -> Bool -> Snapshot -> Clock
sent at continuous Snapshot{snapshotRtt, snapshotCold, snapshotTransfer} =
  Clock (addTime snapshotRtt at) (max snapshotTransfer startup) continuous
 where
  startup = if continuous then snapshotRtt else snapshotCold

-- | The previous reply's handler returns after its last byte arrived. Its
-- return time thus covers both arrival and local processing. Time spent
-- behind that reply also counts towards this request's transit allowance.
deadline :: Maybe Time -> Clock -> Time
deadline ready clock = let (_, limit, _) = headTiming ready clock in limit

-- | Activation time, deadline, and whether the pipeline was already busy.
headTiming :: Maybe Time -> Clock -> (Time, Time, Bool)
headTiming ready (Clock transit service continuous) =
  let start = maybe transit (max transit) ready
   in (start, addTime service start, continuous)
