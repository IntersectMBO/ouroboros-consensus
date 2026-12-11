{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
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
  , emptyLeiosNotifyPeerState
  , onLeiosNotifyAnnouncement
  , pruneLeiosNotifyPeerState
  , rememberLeiosVoteAdded
  ) where

import Cardano.Crypto.Leios (LeiosCommittee, LeiosSeatId, Weight)
import Cardano.Ledger.BaseTypes (unboundRational)
import Control.Monad (foldM, when)
import Control.Monad.Except (Except, ExceptT, liftEither, throwError, withExcept, withExceptT)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import Data.Typeable (Typeable)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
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
  ( RelativeTime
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
-- Only an announcement adds to it, and every entry is for an election at or
-- after 'lnpsPruneSlot'; the node prunes it as its immutable tip advances.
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
  , lnpsVotes :: !(Set (SlotNo, LeiosSeatId))
  -- ^ The slots and seats this peer has had a vote accepted into the node's
  -- 'Ouroboros.Consensus.Leios.VoteState.VoteState' for.
  --
  -- Only 'rememberLeiosVoteAdded' adds to this, once the vote has cleared
  -- every check, cryptographic ones included; see 'checkLeiosVotes'.
  }
  deriving stock Generic

deriving anyclass instance NoThunks (Header blk) => NoThunks (LeiosNotifyPeerState blk)

emptyLeiosNotifyPeerState :: LeiosNotifyPeerState blk
emptyLeiosNotifyPeerState =
  MkLeiosNotifyPeerState
    { lnpsPruneSlot = SlotNo 0
    , lnpsAnnouncements = Announcements.empty
    , lnpsBodyOffers = Set.empty
    , lnpsClosureOffers = Set.empty
    , lnpsAnnouncedRbHashes = Map.empty
    , lnpsVotes = Set.empty
    }

-- | Forget everything about elections before the given slot, which is the
-- immutable tip's.
pruneLeiosNotifyPeerState ::
  forall blk.
  (ConvertRawHash blk, GetHeader blk) =>
  SlotNo ->
  LeiosNotifyPeerState blk ->
  LeiosNotifyPeerState blk
pruneLeiosNotifyPeerState immTipSlot st
  | lnpsPruneSlot st < immTipSlot =
      MkLeiosNotifyPeerState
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
        , lnpsVotes = Set.dropWhileAntitone (\(slot, _seat) -> slot < immTipSlot) (lnpsVotes st)
        }
  | otherwise = st
 where
  (prunedAnnouncements, announcements) =
    Announcements.prune immTipSlot (lnpsAnnouncements st)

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
  | -- | An accepted vote turned out to be invalid.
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
-- This does not check a vote's seat or signature, nor does it touch the
-- peer's state: the node's 'VoteState' checks those, once per vote, unless
-- copies arrive simultaneously, so a badly signed copy of a vote the node
-- already has costs it only the bytes; see 'ExnLeiosInvalidVote'. Only once a
-- vote clears that check too does 'rememberLeiosVoteAdded' add it to the
-- peer's state, so that a peer cannot grow its state with votes an honest
-- peer never has accepted, however many of those it sends.
--
-- Two votes of the same seat and election within the one 'NonEmpty' are
-- caught here all the same, an honest peer never sending them.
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
  -- | now
  RelativeTime ->
  NonEmpty LeiosVote ->
  LeiosNotifyPeerState blk ->
  Except ExnLeiosNotifyInvalidVotes [AcceptedVote]
checkLeiosVotes cfg skew immLedger now votes peerSt =
  reverse . snd <$> foldM checkOne (Set.empty, []) votes
 where
  checkOne (seenInBatch, accepted) vote = do
    slot <-
      maybe (throwError (ExnLeiosVoteWithoutAnnouncement rbHash)) pure $
        Map.lookup rbHash (lnpsAnnouncedRbHashes peerSt)
    when (Set.member (slot, seat) (lnpsVotes peerSt) || Set.member (slot, seat) seenInBatch) $
      throwError (ExnLeiosRepeatedVote slot seat)
    (onset, _slotLength) <-
      liftEither . first (const (ExnLeiosVoteOutsideHorizon rbHash slot)) $
        HardFork.runQuery
          (HardFork.slotToWallclock slot)
          (hardForkSummary (configLedger cfg) (ledgerState immLedger))
    let age = diffRelTime now onset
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
    when (now < addRelTime (negate (InFutureCheck.unClockSkew skew)) (voteFrom window)) $
      throwError (ExnLeiosVoteTooEarly rbHash slot age)
    when (now > addRelTime voteLateGrace (voteUntil window)) $
      throwError (ExnLeiosVoteTooLate rbHash slot age)
    pure
      ( Set.insert (slot, seat) seenInBatch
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

-- | Remember that this peer's vote of this seat in this election was added to
-- the node's 'VoteState', so that it may not send another of the same seat and
-- election; see 'checkLeiosVotes'.
rememberLeiosVoteAdded ::
  SlotNo -> LeiosSeatId -> LeiosNotifyPeerState blk -> LeiosNotifyPeerState blk
rememberLeiosVoteAdded slot seat st = st{lnpsVotes = Set.insert (slot, seat) (lnpsVotes st)}

-- | How much later than its deadline a vote may arrive without the node
-- disconnecting the peer: enough for transmission, clock skew, and votes queued
-- behind other traffic. Such a vote is too late to use, and the node's
-- 'VoteState' traces it.
--
-- TODO magic number; measure buffer bloat on a loaded network.
voteLateGrace :: NominalDiffTime
voteLateGrace = 60
