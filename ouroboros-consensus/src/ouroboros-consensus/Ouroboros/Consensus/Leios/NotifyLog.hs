{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

-- | What the node relays to its downstream peers over LeiosNotify.
--
-- The node keeps one log of notifications, in the order it appended them, and
-- every LeiosNotify server reads that log through its own 'NotifyCursor'. So a
-- notification is stored once however many peers it goes to, and a peer that
-- requests slowly merely lags behind in the log, rather than piling up a queue
-- of its own.
--
-- Whoever appends a notification says until when it is worth relaying; the
-- pruner drops it then, and the log does not take one it was pruned past
-- already. So the node relays none longer than 'leiosDeadlinePrunerInterval'
-- after that. A peer that connects late starts at the log's oldest
-- notification, so it still receives everything worth relaying, and a
-- notification is never worth relaying longer than the announcement it is
-- about, so a peer always receives the announcement first. A cursor that falls
-- behind pruning merely skips what was pruned.
module Ouroboros.Consensus.Leios.NotifyLog
  ( Notification (..)
  , NotifyCursor
  , NotifyLog
  , appendNotifyLog
  , newNotifyLog
  , nextNotifyLog
  , flushVotesNotifyLog
  , leiosOfferRelay
  , notifyLogStart
  , pruneNotifyLog
  ) where

import Control.Monad (forM_, forever, unless)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Void (Void)
import Data.Word (Word64)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.Block (Header)
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( RelativeTime (..)
  )
import Ouroboros.Consensus.Leios.Acquisitions (LeiosAcquisition (..))
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement (..))
import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , ElectionId (..)
  , LeiosPoint (..)
  , LeiosVote
  )
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( AnnouncingHeader (..)
  )
import Ouroboros.Consensus.Util.IOLike
  ( IOLike
  , STM
  , StrictTVar
  , atomically
  , modifyTVar
  , newTVarIO
  , readTVar
  , retry
  , writeTVar
  )

-- | A notification the node relays.
data Notification blk
  = -- | An announcement.
    NotifyAnnouncement !(AnnouncingHeader blk)
  | NotifyVote !LeiosVote
  | -- | An offer of an endorser block's body, at its size.
    NotifyBlockOffer !LeiosPoint !BytesSize
  | -- | An offer of an endorser block's closure.
    NotifyBlockTxsOffer !LeiosPoint
  deriving stock Generic

deriving anyclass instance NoThunks (Header blk) => NoThunks (Notification blk)

-- | The node's log of notifications to relay.
data NotifyLog m blk = MkNotifyLog
  { notifyEntries :: !(StrictTVar m (Map NotifyCursor (Notification blk)))
  -- ^ Each notification, at the position it was appended at.
  , notifyEnd :: !(StrictTVar m NotifyCursor)
  -- ^ Where the next notification will be appended.
  , notifyExpiry :: !(StrictTVar m (Map RelativeTime (Set NotifyCursor)))
  -- ^ The position of each notification, by until when it is worth relaying,
  -- so that pruning visits only what expires.
  , notifyPrunedAt :: !(StrictTVar m RelativeTime)
  -- ^ When the log was last pruned.
  , notifyAnnouncedUntil :: !(StrictTVar m (Map LeiosPoint RelativeTime))
  -- ^ Each point the log holds an announcement at, and until when that
  -- announcement is worth relaying.
  }

-- | A position in the log, which only ever grows.
newtype NotifyCursor = MkNotifyCursor Word64
  deriving stock (Eq, Ord, Show)
  deriving newtype NoThunks

-- | Where a downstream peer starts reading: before every notification,
-- including the ones already pruned.
notifyLogStart :: NotifyCursor
notifyLogStart = MkNotifyCursor 0

newNotifyLog :: (IOLike m, NoThunks (Header blk)) => m (NotifyLog m blk)
newNotifyLog =
  MkNotifyLog
    <$> newTVarIO Map.empty
    <*> newTVarIO notifyLogStart
    <*> newTVarIO Map.empty
    <*> newTVarIO (RelativeTime 0)
    <*> newTVarIO Map.empty

-- | Append a notification worth relaying until the given time, unless the log
-- was pruned past it already.
--
-- After that time, the notification is of no use to a downstream peer: a vote's
-- deadline, or when an announcement is too old to relay. Either leaves a
-- grace, for transmission and queueing, before the peer would reject it.
appendNotifyLog ::
  IOLike m =>
  NotifyLog m blk -> Notification blk -> RelativeTime -> STM m ()
appendNotifyLog notifyLog n expires = do
  prunedAt <- readTVar (notifyPrunedAt notifyLog)
  unless (expires < prunedAt) $ do
    end <- readTVar (notifyEnd notifyLog)
    modifyTVar (notifyEntries notifyLog) (Map.insert end n)
    modifyTVar (notifyExpiry notifyLog) (Map.insertWith Set.union expires (Set.singleton end))
    writeTVar (notifyEnd notifyLog) (succCursor end)
    case n of
      NotifyAnnouncement anc ->
        modifyTVar (notifyAnnouncedUntil notifyLog) (Map.insertWith max (announcedPoint anc) expires)
      NotifyVote{} -> pure ()
      NotifyBlockOffer{} -> pure ()
      NotifyBlockTxsOffer{} -> pure ()

-- | The first notification at or after the cursor, and the cursor just past
-- it.
--
-- Retries until there is such a notification.
nextNotifyLog ::
  IOLike m =>
  NotifyLog m blk ->
  NotifyCursor ->
  STM m (Notification blk, NotifyCursor)
nextNotifyLog notifyLog cursor = do
  entries <- readTVar (notifyEntries notifyLog)
  case Map.lookupGE cursor entries of
    Nothing -> retry
    Just (at, n) -> pure (n, succCursor at)

-- | Get all votes at and after the cursor, at most the given number and up to the first
-- notification that is not a vote.
--
-- Unlike 'nextNotifyLog', never retries.
flushVotesNotifyLog ::
  IOLike m =>
  NotifyLog m blk ->
  -- | Max number of votes to retrieve.
  Int ->
  -- | Starting point in the log.
  NotifyCursor ->
  STM m ([LeiosVote], NotifyCursor)
flushVotesNotifyLog notifyLog limit cursor = do
  entries <- readTVar (notifyEntries notifyLog)
  pure $
    go limit cursor [] $
      Map.toAscList (Map.dropWhileAntitone (< cursor) entries)
 where
  go remaining !current votes nextEntries
    | remaining <= 0 = (reverse votes, current)
    | otherwise =
        case nextEntries of
          (at, NotifyVote vote) : rest ->
            go (remaining - 1) (succCursor at) (vote : votes) rest
          _ ->
            (reverse votes, current)

-- | Prune every notification no longer worth relaying at the given time.
--
-- Leaves the notifications untouched if there is none, so as not to wake every
-- server reading them.
pruneNotifyLog :: IOLike m => NotifyLog m blk -> RelativeTime -> STM m ()
pruneNotifyLog notifyLog now = do
  modifyTVar (notifyPrunedAt notifyLog) (max now)
  (expired, unexpired) <- Map.spanAntitone (< now) <$> readTVar (notifyExpiry notifyLog)
  unless (Map.null expired) $ do
    writeTVar (notifyExpiry notifyLog) unexpired
    modifyTVar (notifyEntries notifyLog) (`Map.withoutKeys` Set.unions expired)
    modifyTVar (notifyAnnouncedUntil notifyLog) (Map.filter (>= now))

-- | The point of the endorser block an announcement announces.
announcedPoint :: AnnouncingHeader blk -> LeiosPoint
announcedPoint anc =
  MkLeiosPoint (electionSlot (ancElectionId anc)) (announcementEbHash (ancAnnouncement anc))

succCursor :: NotifyCursor -> NotifyCursor
succCursor (MkNotifyCursor n) = MkNotifyCursor (n + 1)

-- | Offer each endorser block body and closure the node acquires, at its point,
-- if the log still holds an announcement at that point, and only then: a
-- downstream peer that reads the log has then received the announcement before
-- the offer. Each offer is worth relaying exactly as long as its announcement.
-- The node acquires a body, and a closure, at most once per point, so this
-- offers each at a point at most once, as a downstream peer requires.
--
-- So the node never offers an endorser block whose closure it held before it
-- restarted, since it does not acquire those again
-- ('Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel.newLeiosFetchKernel'),
-- even if a peer sends its announcement again and the node relays that. This
-- gap is deliberate and not worth closing: it only affects an announcement
-- still young enough to relay just after a restart, and downstream peers can
-- fetch that endorser block from any other node that offers it.
--
-- An acquisition may name a point whose writes the LeiosDB dropped (see
-- 'LeiosAcquisition'). This offers none at such a point: by configuration,
-- announcements expire before reaching the immutable tip
-- ('Ouroboros.Consensus.Leios.AnnounceState.maxAnnouncementAgeSend'), so the log
-- holds none there.
leiosOfferRelay ::
  IOLike m =>
  -- | the next acquisition, from a subscription made before the node could
  -- acquire anything
  STM m LeiosAcquisition ->
  NotifyLog m blk ->
  m Void
leiosOfferRelay next notifyLog =
  forever $ atomically $ do
    acquired <- next
    announcedUntil <- readTVar (notifyAnnouncedUntil notifyLog)
    case acquired of
      AcquiredEb point bodySize _closure _from ->
        forM_ (Map.lookup point announcedUntil) $
          appendNotifyLog notifyLog (NotifyBlockOffer point bodySize)
      AcquiredEbTxs point ->
        forM_ (Map.lookup point announcedUntil) $
          appendNotifyLog notifyLog (NotifyBlockTxsOffer point)
