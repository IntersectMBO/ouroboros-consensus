{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}

-- | What one LeiosNotify client remembers about its upstream peer, and how it
-- judges that peer's replies against it.
module Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.State
  ( ExnLeiosNotifyInvalidAnnouncement (..)
  , ExnLeiosNotifyInvalidVotes (..)
  , InvalidVoteReason (..)
  , AcceptedVote (..)
  , checkLeiosVotes
  , VoteWindow (..)
  , leiosVoteWindow
  , voteLateGrace
  , ExnLeiosNotifyInvalidOffer (..)
  , checkLeiosBlockOffer
  , checkLeiosClosureOffer
  , LeiosNotifyPeerState (..)
  , LeiosNotifySlotVotes (..)
  , LeiosSeatSet
  , emptyLeiosSeatSet
  , memberLeiosSeat
  , insertLeiosSeat
  , sizeLeiosSeatSet
  , emptyLeiosNotifyPeerState
  , onLeiosNotifyAnnouncement
  , pruneLeiosNotifyPeerState
  , pruneLeiosNotifyPeerVotes
  ) where

import Cardano.Crypto.Leios (LeiosCommittee, LeiosSeatId (..), Weight, resolveLeiosSeat)
import Cardano.Ledger.BaseTypes (unboundRational)
import Control.Monad (foldM, when)
import Control.Monad.Except (Except, ExceptT, liftEither, throwError, withExcept, withExceptT)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import qualified Data.Foldable as Foldable
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import Data.Typeable (Typeable)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks, OnlyCheckWhnfNamed (..))
import Ouroboros.Consensus.Block
  ( BlockProtocol
  , ConvertRawHash (..)
  , GetHeader (..)
  , Header
  , Proxy (..)
  , SlotNo (..)
  , WithOrigin (NotOrigin)
  , blockSlot
  )
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( RelativeTime (..)
  , SystemTime (..)
  , addRelTime
  , diffRelTime
  )
import Ouroboros.Consensus.Config (TopLevelConfig, configLedger)
import Ouroboros.Consensus.Forecast (OutsideForecastRange, forecastFor)
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory (..))
import qualified Ouroboros.Consensus.HardFork.History as HardFork
import Ouroboros.Consensus.HeaderValidation (OtherHeaderEnvelopeError)
import Ouroboros.Consensus.Ledger.Abstract (EmptyMK, getTipSlot)
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerState, ledgerState)
import Ouroboros.Consensus.Ledger.SupportsProtocol (LedgerSupportsProtocol, ledgerViewForecastAt)
import Ouroboros.Consensus.Leios.AnnounceState
  ( AnnounceState (ageLimits)
  , WhetherEquivocationProof (..)
  , WhetherNewAnnouncement (..)
  , onValidAnnouncement
  )
import Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , LeiosLedgerView (..)
  , LeiosProtocol (..)
  )
import Ouroboros.Consensus.Leios.Types
  ( BytesSize
  , LeiosPoint (..)
  , LeiosVote (..)
  , RankingBlockHash
  , milliseconds32ToNominalDiffTime
  )
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client.InFutureCheck as InFutureCheck
import qualified Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements as Announcements
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( AnnouncementInvalidity
  , AnnouncingHeader (ancAnnouncement, ancElectionId)
  , ValidAnnouncement
  , announcementValidity
  , announcingRbHash
  , mkAnnouncingHeader
  )
import Ouroboros.Consensus.Protocol.Abstract (ValidationErr)
import Ouroboros.Consensus.Util.IOLike (Exception, IOLike, STM, atomically)

-- | What one LeiosNotify client remembers about its upstream peer.
--
-- Every entry is for an election at or after 'lnpsPruneSlot'; the node prunes
-- the state as its immutable tip advances. Vote dedup records are also pruned
-- once votes for their slot are too late to receive.
data LeiosNotifyPeerState blk = MkLeiosNotifyPeerState
  { lnpsPruneSlot :: !SlotNo
  -- ^ The slot the state has been pruned up to.
  , lnpsAnnouncements :: !(Announcements.State (AnnouncingHeader blk))
  -- ^ What this peer has announced, for dedup and equivocation counting.
  , lnpsBodyOffers :: !(Set LeiosPoint)
  -- ^ Which endorser blocks this peer has offered the body of, so that
  -- repeating an offer costs it the connection.
  , lnpsClosureOffers :: !(Set LeiosPoint)
  -- ^ Likewise, which it has offered the transaction closure of.
  , lnpsAnnouncedRbHashes :: !(Map RankingBlockHash SlotNo)
  -- ^ The announcing blocks this peer has sent, with their election slots, so
  -- that its votes can be held to them.
  , lnpsVotes :: !(Map SlotNo LeiosNotifySlotVotes)
  -- ^ The seats this peer has sent votes for in each slot, and when those votes
  -- become too late to receive (including 'voteLateGrace'). The deadline is
  -- stored once per slot. Each seat exists in its slot's committee, bounding
  -- the entries per slot by the committee size.
  , lnpsVotesPrunedAt :: !RelativeTime
  -- ^ The latest time at which vote dedup records were pruned. A receive time
  -- sampled before pruning must not let a forgotten vote back in.
  }
  deriving stock Generic

deriving anyclass instance NoThunks (Header blk) => NoThunks (LeiosNotifyPeerState blk)

-- | Votes received from one peer for one slot. See 'pruneLeiosNotifyPeerVotes'
-- for the retention policy.
data LeiosNotifySlotVotes = MkLeiosNotifySlotVotes
  { lnsvReceiveUntil :: !RelativeTime
  -- ^ Inclusive receive deadline for this slot, including 'voteLateGrace'.
  , lnsvSeats :: !LeiosSeatSet
  -- ^ Isomorphic to @Set LeiosSeatId@. The wrapped 'IntSet' packs dense seat
  -- indices into bitmap leaves, avoiding a tree node and boxed key per seat.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

-- | A compact representation of @Set LeiosSeatId@. Every stored 'Int' must
-- be in the @Word16@ range. The private 'UnsafeLeiosSeatSet' constructor does
-- not check this invariant; the operations below maintain it by inserting only
-- 'LeiosSeatId' values. Under that invariant, these lossless conversions
-- describe the intended isomorphism:
--
-- @
-- fromSetLeiosSeatId :: Set LeiosSeatId -> LeiosSeatSet
-- fromSetLeiosSeatId =
--   UnsafeLeiosSeatSet . IntSet.fromDistinctAscList
--     . map (fromIntegral . leiosSeatIndex) . Set.toAscList
--
-- toSetLeiosSeatId :: LeiosSeatSet -> Set LeiosSeatId
-- toSetLeiosSeatId =
--   Set.fromDistinctAscList . map (LeiosSeatId . fromIntegral)
--     . IntSet.toAscList . getLeiosSeatSet
-- @
--
-- Normal operations work directly on the wrapped 'IntSet'.
newtype LeiosSeatSet = UnsafeLeiosSeatSet {getLeiosSeatSet :: IntSet}
  deriving stock (Eq, Show)
  -- IntSet's spine is strict and its elements are unpacked, so WHNF suffices.
  deriving NoThunks via OnlyCheckWhnfNamed "LeiosSeatSet" LeiosSeatSet

-- | The empty seat set.
emptyLeiosSeatSet :: LeiosSeatSet
emptyLeiosSeatSet = UnsafeLeiosSeatSet IntSet.empty

-- | Whether the set contains a seat.
memberLeiosSeat :: LeiosSeatSet -> LeiosSeatId -> Bool
memberLeiosSeat seats seat =
  IntSet.member (fromIntegral (leiosSeatIndex seat)) (getLeiosSeatSet seats)

-- | Insert a seat, preserving the @Word16@ index invariant.
insertLeiosSeat :: LeiosSeatSet -> LeiosSeatId -> LeiosSeatSet
insertLeiosSeat seats seat =
  UnsafeLeiosSeatSet $
    IntSet.insert (fromIntegral (leiosSeatIndex seat)) (getLeiosSeatSet seats)

-- | The number of distinct seats in the set.
sizeLeiosSeatSet :: LeiosSeatSet -> Int
sizeLeiosSeatSet = IntSet.size . getLeiosSeatSet

emptyLeiosNotifyPeerState :: LeiosNotifyPeerState blk
emptyLeiosNotifyPeerState =
  MkLeiosNotifyPeerState
    { lnpsPruneSlot = SlotNo 0
    , lnpsAnnouncements = Announcements.empty
    , lnpsBodyOffers = Set.empty
    , lnpsClosureOffers = Set.empty
    , lnpsAnnouncedRbHashes = Map.empty
    , lnpsVotes = Map.empty
    , lnpsVotesPrunedAt = RelativeTime 0
    }

-- | Forget all entries for elections before the given slot, which is the
-- immutable tip's. Vote dedup records will normally have been pruned earlier
-- by 'pruneLeiosNotifyPeerVotes' at their receive deadlines.
pruneLeiosNotifyPeerState ::
  forall blk.
  (ConvertRawHash blk, GetHeader blk) =>
  SlotNo ->
  LeiosNotifyPeerState blk ->
  LeiosNotifyPeerState blk
pruneLeiosNotifyPeerState immTipSlot st
  | lnpsPruneSlot st < immTipSlot =
      st
        { lnpsPruneSlot = immTipSlot
        , lnpsAnnouncements = announcements
        , lnpsBodyOffers =
            -- 'LeiosPoint' orders slot-first, so the pruned points are a prefix.
            Set.dropWhileAntitone (\p -> pointSlotNo p < immTipSlot) (lnpsBodyOffers st)
        , lnpsClosureOffers =
            Set.dropWhileAntitone (\p -> pointSlotNo p < immTipSlot) (lnpsClosureOffers st)
        , lnpsAnnouncedRbHashes =
            Foldable.foldl'
              (\m anc -> Map.delete (announcingRbHash anc) m)
              (lnpsAnnouncedRbHashes st)
              prunedAnnouncements
        , lnpsVotes = Map.dropWhileAntitone (< immTipSlot) (lnpsVotes st)
        }
  | otherwise = st
 where
  (prunedAnnouncements, announcements) =
    Announcements.prune immTipSlot (lnpsAnnouncements st)

-- | Forget a slot's vote dedup records once every further vote for it would
-- be rejected as too late, even with 'voteLateGrace'. This does not depend on
-- the immutable tip advancing. Keep records at the deadline itself, since the
-- receive check accepts votes then.
--
-- The map is ordered by slot, but receive deadlines need not increase with
-- slots: a parameter update at an epoch boundary can shorten the vote window.
-- Expired entries therefore need not form a prefix, so using
-- 'Map.dropWhileAntitone' to prune by deadline would be incorrect.
--
-- This linear scan visits one bucket per populated election slot, not its
-- seats. With fixed parameters and regular pruning, retained slot onsets span
-- L_vote + L_diff + voteLateGrace + clock skew, plus a pruning interval.
-- For example, L_hdr = 1 s, L_vote = 4 s and L_diff = 7 s give a receive
-- deadline 74 s after onset, including the 60 s grace. With 2 s clock skew
-- and a 1 s pruning interval, the onset range is about 74 s: roughly 75
-- one-second slots, of which about four are populated on average at f = 0.05.
pruneLeiosNotifyPeerVotes :: RelativeTime -> LeiosNotifyPeerState blk -> LeiosNotifyPeerState blk
pruneLeiosNotifyPeerVotes now st
  | lnpsVotesPrunedAt st < now =
      st
        { lnpsVotes = Map.filter ((now <=) . lnsvReceiveUntil) (lnpsVotes st)
        , lnpsVotesPrunedAt = now
        }
  | otherwise = st

-- | Thrown when a peer's offer over LeiosNotify is one an honest peer would not
-- send; the ensuing thread death disconnects it.
--
-- Without these checks, peers could send bogus offers, and there are infinitely
-- many of those.
data ExnLeiosNotifyInvalidOffer
  = -- | A body offer of an endorser block this peer never announced.
    ExnLeiosBlockOfferWithoutAnnouncement
      !LeiosPoint
      -- | the size it claimed
      !BytesSize
  | -- | A body offer claiming no bytes, or more bytes than the ledger lets an
    -- endorser block in that slot have.
    ExnLeiosBlockOfferBadSize
      !LeiosPoint
      -- | the size it claimed
      !BytesSize
      -- | the most the ledger allows
      !BytesSize
  | -- | A second body offer of an endorser block.
    ExnLeiosRepeatedBlockOffer !LeiosPoint
  | -- | A closure offer of an endorser block this peer never announced.
    ExnLeiosClosureOfferWithoutAnnouncement !LeiosPoint
  | -- | A second closure offer of an endorser block.
    ExnLeiosRepeatedClosureOffer !LeiosPoint
  | -- | An offer below the slot this peer's state has been pruned to, which is
    -- therefore unanswerable on its own terms.
    --
    -- An honest server never trips this: it offers an endorser block only at an
    -- announcement it relays, and only until shortly after that announcement is
    -- 'maxAnnouncementAgeSend' old, which must be far younger than any peer's
    -- immutable tip.
    ExnLeiosOfferTooOld
      !LeiosPoint
      -- | the slot this peer's state has been pruned to
      !SlotNo
  | -- | A body offer whose slot the immutable tip cannot forecast to. Its
    -- announcement was validated by such a forecast, from an older immutable
    -- tip, so this should never happen.
    ExnLeiosBlockOfferOutsideHorizon !LeiosPoint !OutsideForecastRange
  deriving Show

instance Exception ExnLeiosNotifyInvalidOffer

-- | Accept a peer's 'MsgLeiosBlockOffer', or say why the peer must go.
--
-- A peer may offer only an endorser block it has itself announced. That is
-- what stops an offer from being an independent way to make us track an
-- endorser block, outside the two-per-election cap on announcements.
--
-- Only the point is held to the announcements; the size is free, within the
-- ledger's bound. An offer claims to hold a body, and whoever holds a body
-- knows its size, so a peer may well state a size that no announcement we
-- received claimed.
checkLeiosBlockOffer ::
  forall blk.
  LedgerSupportsProtocol blk =>
  TopLevelConfig blk ->
  -- | the immutable tip's ledger state
  ExtLedgerState blk EmptyMK ->
  LeiosPoint ->
  BytesSize ->
  LeiosNotifyPeerState blk ->
  Except ExnLeiosNotifyInvalidOffer (LeiosNotifyPeerState blk)
checkLeiosBlockOffer cfg immLedger point claimed st
  | pointSlotNo point < lnpsPruneSlot st =
      throwError $ ExnLeiosOfferTooOld point (lnpsPruneSlot st)
  | Set.member point (lnpsBodyOffers st) =
      throwError $ ExnLeiosRepeatedBlockOffer point
  | not (announcedIt point st) =
      throwError $ ExnLeiosBlockOfferWithoutAnnouncement point claimed
  | otherwise = do
      view <-
        withExcept (ExnLeiosBlockOfferOutsideHorizon point) $
          forecastFor
            (ledgerViewForecastAt (configLedger cfg) (ledgerState immLedger))
            (pointSlotNo point)
      let bound = maybe 0 llvMaxEbBodySize $ getLeiosLedgerView (Proxy @(BlockProtocol blk)) view
      if claimed == 0 || claimed > bound
        then throwError $ ExnLeiosBlockOfferBadSize point claimed bound
        else pure st{lnpsBodyOffers = Set.insert point (lnpsBodyOffers st)}

-- | Accept a peer's 'MsgLeiosBlockTxsOffer', or say why the peer must go.
--
-- Held to the same announcement as the body offer and otherwise independent of
-- it: either may arrive first, or alone. So a LeiosNotify server never has to
-- track what it has already offered a peer in order to synthesise a body offer
-- ahead of a closure offer.
checkLeiosClosureOffer ::
  LeiosPoint ->
  LeiosNotifyPeerState blk ->
  Except ExnLeiosNotifyInvalidOffer (LeiosNotifyPeerState blk)
checkLeiosClosureOffer point st
  | pointSlotNo point < lnpsPruneSlot st =
      throwError $ ExnLeiosOfferTooOld point (lnpsPruneSlot st)
  | Set.member point (lnpsClosureOffers st) =
      throwError $ ExnLeiosRepeatedClosureOffer point
  | not (announcedIt point st) =
      throwError $ ExnLeiosClosureOfferWithoutAnnouncement point
  | otherwise =
      pure st{lnpsClosureOffers = Set.insert point (lnpsClosureOffers st)}

-- | Whether this peer has announced this endorser block.
announcedIt :: LeiosPoint -> LeiosNotifyPeerState blk -> Bool
announcedIt point st =
  any
    (\ancHdr -> announcementEbHash (ancAnnouncement ancHdr) == pointEbHash point)
    (Announcements.inSlot (pointSlotNo point) (lnpsAnnouncements st))

-- | Thrown when a peer's 'MsgLeiosBlockAnnouncement' is one an honest peer
-- would not send; the ensuing thread death disconnects it.
data ExnLeiosNotifyInvalidAnnouncement blk
  = -- | The header carries no announcement, so it should not have been relayed
    -- as one.
    ExnLeiosNotifyAnnouncementMissing
  | ExnLeiosNotifyInvalidAnnouncement !(Announcements.Error (AnnouncementInvalidity blk))

deriving stock instance
  (Show (ValidationErr (BlockProtocol blk)), Show (OtherHeaderEnvelopeError blk)) =>
  Show (ExnLeiosNotifyInvalidAnnouncement blk)

instance
  ( Typeable blk
  , Show (ValidationErr (BlockProtocol blk))
  , Show (OtherHeaderEnvelopeError blk)
  ) =>
  Exception (ExnLeiosNotifyInvalidAnnouncement blk)

-- | Accept a peer's 'MsgLeiosBlockAnnouncement', or say why the peer must go.
--
-- An accepted announcement goes on to the node's 'AnnounceState', and, if it
-- is new there and proves no equivocation, to the given action, in the same
-- transaction.
onLeiosNotifyAnnouncement ::
  forall m blk.
  ( IOLike m
  , LedgerSupportsProtocol blk
  , ConvertRawHash blk
  ) =>
  SystemTime m ->
  InFutureCheck.SomeHeaderInFutureCheck m blk ->
  TopLevelConfig blk ->
  AnnounceState m blk ->
  -- | what to do with an announcement new to the node that proves no
  -- equivocation, within the transaction that accepts it
  (ValidAnnouncement blk -> STM m ()) ->
  -- | the immutable tip's ledger state
  ExtLedgerState blk EmptyMK ->
  LeiosNotifyPeerState blk ->
  Header blk ->
  ExceptT (ExnLeiosNotifyInvalidAnnouncement blk) m (LeiosNotifyPeerState blk)
onLeiosNotifyAnnouncement systemTime futureCheck cfg announceState onNewFirst immLedger st hdr = do
  anc <- maybe (throwError ExnLeiosNotifyAnnouncementMissing) pure $ mkAnnouncingHeader cfg hdr
  withExceptT ExnLeiosNotifyInvalidAnnouncement $ do
    announcements <-
      liftEither $ Announcements.insert (ancElectionId anc) anc (lnpsAnnouncements st)
    -- The expensive validation comes after the trivial counting checks. Even a
    -- 'StaleOCIN' announcement counts against the peer.
    valid <-
      announcementValidity (ageLimits announceState) systemTime futureCheck cfg immLedger anc
    lift $
      atomically $
        onValidAnnouncement announceState valid >>= \case
          NewAnnouncement NotEquivocationProof -> onNewFirst valid
          NewAnnouncement EquivocationProof -> pure ()
          NotNewAnnouncement -> pure ()
    pure
      st
        { lnpsAnnouncements = announcements
        , lnpsAnnouncedRbHashes =
            Map.insert (announcingRbHash anc) (blockSlot hdr) (lnpsAnnouncedRbHashes st)
        }

-- | Thrown when a peer's 'MsgLeiosVotes' holds a vote an honest peer would not
-- send; the ensuing thread death disconnects it.
data ExnLeiosNotifyInvalidVotes
  = -- | A vote for an announcing block this peer never sent us. This also rules
    -- out a vote in an empty slot.
    ExnLeiosVoteWithoutAnnouncement !RankingBlockHash
  | -- | A second vote from one seat in one slot.
    ExnLeiosRepeatedVote
      -- | the election slot
      !SlotNo
      -- | the seat
      !LeiosSeatId
  | -- | A vote too young to have been cast. Votes are cast 3 L_hdr after the
    -- slot began, the time equivocations take to come to light, widened by the
    -- node's maximum clock skew so that an honest peer is never disconnected.
    ExnLeiosVoteTooEarly
      -- | the announcing block
      !RankingBlockHash
      -- | the election slot
      !SlotNo
      -- | how long after the election slot began the vote arrived
      !NominalDiffTime
  | -- | A vote too old to still be relayed. Votes stop being relayed when
    -- their diffusion period ends, 3 L_hdr + L_vote + L_diff after the slot
    -- began, widened by 'voteLateGrace' so that an honest peer is never
    -- disconnected. A vote for a slot behind the immutable tip is among these,
    -- long past its diffusion period.
    ExnLeiosVoteTooLate
      -- | the announcing block
      !RankingBlockHash
      -- | the election slot
      !SlotNo
      -- | how long after the election slot began the vote arrived
      !NominalDiffTime
  | -- | A vote whose election slot the immutable tip cannot forecast to. Its
    -- announcement was validated by such a forecast, from an older immutable
    -- tip, so this should never happen.
    ExnLeiosVoteOutsideHorizon
      -- | the announcing block
      !RankingBlockHash
      -- | the election slot
      !SlotNo
  | -- | An invalid vote.
    ExnLeiosInvalidVote
      -- | the vote
      !LeiosVote
      -- | the election slot
      !SlotNo
      !InvalidVoteReason
  deriving Show

instance Exception ExnLeiosNotifyInvalidVotes

-- | Why a vote is invalid.
data InvalidVoteReason
  = -- | Its seat is not in the election's committee.
    SeatNotResolvable
  | -- | Its seat is in the election's committee, but holds no key.
    SeatHasNoKey
  | -- | Its signature does not verify under its seat's key.
    BadSignature !Text
  deriving stock (Eq, Show)

-- | A vote a client accepted from its peer, with what the node's 'VoteState'
-- needs to judge and relay it.
data AcceptedVote = MkAcceptedVote
  { acceptedVote :: !LeiosVote
  , voteElectionSlot :: !SlotNo
  , voteCommittee :: !LeiosCommittee
  -- ^ The committee of the election slot's ledger view.
  , acceptedQuorum :: !Weight
  -- ^ The weight of the votes that certify an announcement in the election
  -- slot.
  , voteWindow :: !VoteWindow
  -- ^ See 'leiosVoteWindow'.
  }
  deriving Show

-- | When a vote should be cast and relayed.
data VoteWindow = MkVoteWindow
  { voteFrom :: !RelativeTime
  -- ^ Before this, a downstream peer whose clock is behind ours could reject
  -- the vote.
  , voteUntil :: !RelativeTime
  -- ^ The vote's deadline: the earliest block that can certify its
  -- announcement is in the first slot at or after it, and the node uses no
  -- vote it has only after it.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass NoThunks

-- | When a vote is worth relaying, given its election's ledger view and when
-- its election slot began: from 3 L_hdr after until 3 L_hdr + L_vote + L_diff
-- after.
leiosVoteWindow :: LeiosLedgerView -> RelativeTime -> VoteWindow
leiosVoteWindow MkLeiosLedgerView{llvAnnouncementPeriod, llvVotePeriod, llvDiffusionPeriod} onset =
  MkVoteWindow
    (onset `plus` (3 * lHdr))
    (onset `plus` (3 * lHdr + lVote + lDiff))
 where
  plus = flip addRelTime

  lHdr = milliseconds32ToNominalDiffTime llvAnnouncementPeriod
  lVote = milliseconds32ToNominalDiffTime llvVotePeriod
  lDiff = milliseconds32ToNominalDiffTime llvDiffusionPeriod

-- | Accept a peer's 'MsgLeiosVotes', or say why the peer must go; see
-- 'ExnLeiosNotifyInvalidVotes'.
--
-- This checks that each seat exists in its slot's committee before remembering
-- it, bounding the peer's votes per slot even when the node's 'VoteState'
-- ignores them. Repeats are rejected regardless of whether 'VoteState' added
-- the first vote.
--
-- This does not check signatures. 'VoteState' checks those when adding a new
-- vote, once unless copies arrive simultaneously, so a badly signed copy of
-- a vote the node already has costs it only the bytes; see
-- 'ExnLeiosInvalidVote'.
checkLeiosVotes ::
  forall blk.
  ( LedgerSupportsProtocol blk
  , HasHardForkHistory blk
  ) =>
  TopLevelConfig blk ->
  -- | the most that an honest peer's clock may differ from ours
  InFutureCheck.ClockSkew ->
  -- | the immutable tip's ledger state
  ExtLedgerState blk EmptyMK ->
  -- | when the votes message was received
  RelativeTime ->
  NonEmpty LeiosVote ->
  LeiosNotifyPeerState blk ->
  Except ExnLeiosNotifyInvalidVotes (LeiosNotifyPeerState blk, [AcceptedVote])
checkLeiosVotes cfg skew immLedger receivedAt votes st0 =
  fmap reverse <$> foldM checkOne (st0, []) votes
 where
  -- The deadline pruner can run after the caller sampled the receive time.
  -- Also keep forgotten votes too late if the wall clock moves backwards.
  at = max receivedAt (lnpsVotesPrunedAt st0)

  checkOne (st, accepted) vote = do
    slot <-
      maybe (throwError (ExnLeiosVoteWithoutAnnouncement rbHash)) pure $
        Map.lookup rbHash (lnpsAnnouncedRbHashes st)
    let seatsInSlot = maybe emptyLeiosSeatSet lnsvSeats $ Map.lookup slot (lnpsVotes st)
    when (memberLeiosSeat seatsInSlot seat) $
      throwError (ExnLeiosRepeatedVote slot seat)
    (onset, _slotLength) <-
      liftEither . first (const (ExnLeiosVoteOutsideHorizon rbHash slot)) $
        HardFork.runQuery
          (HardFork.slotToWallclock slot)
          (hardForkSummary (configLedger cfg) (ledgerState immLedger))
    let age = diffRelTime at onset
    -- 'forecastFor' cannot judge a slot behind its anchor, the immutable tip.
    when (NotOrigin slot < getTipSlot (ledgerState immLedger)) $
      throwError (ExnLeiosVoteTooLate rbHash slot age)
    view <-
      withExcept (const (ExnLeiosVoteOutsideHorizon rbHash slot)) $
        forecastFor
          (ledgerViewForecastAt (configLedger cfg) (ledgerState immLedger))
          slot
    -- Without Leios at this slot, the protocol announces nothing there, so no
    -- vote in it can have an announcement.
    leiosView@MkLeiosLedgerView{llvCommittee, llvQuorumStakeThreshold} <-
      maybe (throwError (ExnLeiosVoteWithoutAnnouncement rbHash)) pure $
        getLeiosLedgerView (Proxy @(BlockProtocol blk)) view
    let window = leiosVoteWindow leiosView onset
        receiveUntil = addRelTime voteLateGrace (voteUntil window)
    when (at < addRelTime (negate (InFutureCheck.unClockSkew skew)) (voteFrom window)) $
      throwError (ExnLeiosVoteTooEarly rbHash slot age)
    when (at > receiveUntil) $
      throwError (ExnLeiosVoteTooLate rbHash slot age)
    when (isNothing (resolveLeiosSeat llvCommittee seat)) $
      throwError (ExnLeiosInvalidVote vote slot SeatNotResolvable)
    pure
      ( st
          { lnpsVotes =
              Map.insert
                slot
                (MkLeiosNotifySlotVotes receiveUntil (insertLeiosSeat seatsInSlot seat))
                (lnpsVotes st)
          }
      , MkAcceptedVote
          vote
          slot
          llvCommittee
          (unboundRational llvQuorumStakeThreshold)
          window
          : accepted
      )
   where
    rbHash = voteAnnouncingRbHash vote
    seat = voteSeatId vote

-- | How much later than its deadline a vote may arrive without the node
-- disconnecting the peer: enough for transmission, clock skew, and votes queued
-- behind other traffic. Such a vote is too late to use, and the node's
-- 'VoteState' traces it.
--
-- TODO magic number; measure buffer bloat on a loaded network.
voteLateGrace :: NominalDiffTime
voteLateGrace = 60
