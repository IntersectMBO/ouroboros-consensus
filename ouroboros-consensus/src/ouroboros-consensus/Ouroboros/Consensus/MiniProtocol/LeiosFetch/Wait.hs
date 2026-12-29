-- | Coordinator wakeups from coalesced readiness, an absolute policy deadline,
-- or the idle fallback. No request deadline is created or renewed here.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait
  ( Readiness
  , newReadiness
  , awaitReadiness
  , notifyReadiness
  , waitForWakeup
  ) where

import qualified Control.Concurrent.Class.MonadSTM.Strict as S
import Control.Monad (void, when)
import Control.Monad.Class.MonadSTM (MonadSTM (STM), atomically, retry)
import Control.Monad.Class.MonadThrow (MonadMask, bracket)
import Control.Monad.Class.MonadTime.SI (Time, addTime, diffTime, getMonotonicTime)
import Control.Monad.Class.MonadTimer.SI (MonadTimer (registerDelayCancellable), TimeoutState (..))
import Data.Maybe (isNothing)

-- | A single coordinator consumes one signal before each planning pass.
-- Concurrent notifications coalesce. A notification during planning remains
-- pending for the next pass.
newtype Readiness m = Readiness (S.StrictTMVar m ())

newReadiness :: MonadSTM m => STM m (Readiness m)
newReadiness = Readiness <$> S.newEmptyTMVar

awaitReadiness :: MonadSTM m => Readiness m -> STM m ()
awaitReadiness (Readiness ready) = S.takeTMVar ready

-- | Publish the signal in the same transaction as the change where possible.
notifyReadiness :: MonadSTM m => Readiness m -> STM m ()
notifyReadiness (Readiness ready) = void $ S.tryPutTMVar ready ()

-- | Consume a pending signal even when a deadline is already due. Otherwise
-- wait for a signal or the earliest deadline, with a 500 ms idle fallback.
waitForWakeup :: (MonadTimer m, MonadMask m) => Readiness m -> Maybe Time -> m ()
waitForWakeup signal@(Readiness ready) deadline = do
  now <- getMonotonicTime
  let fallback = addTime 0.5 now
      target = maybe fallback (min fallback) deadline
  pending <- atomically $ S.tryTakeTMVar ready
  when (isNothing pending && now < target) $
    withTimerAt target $
      \timer -> atomically $ awaitReadiness signal `S.orElse` timer

-- | Register the remaining duration through the SI timer API. Timer resolution
-- may wake the caller early: it must check the absolute deadline against the
-- current time before expiring requests. The bracket cancels the registration
-- on readiness, timer completion or an exceptional exit.
withTimerAt :: (MonadTimer m, MonadMask m) => Time -> (STM m () -> m a) -> m a
withTimerAt target action = bracket acquire (\(_, cancelTimer) -> cancelTimer) $ \(readTimer, _) ->
  action $ do
    state <- readTimer
    case state of
      TimeoutFired -> pure ()
      _ -> retry
 where
  acquire = do
    now <- getMonotonicTime
    if target <= now
      then pure (pure TimeoutFired, pure ())
      else registerDelayCancellable (diffTime target now)
