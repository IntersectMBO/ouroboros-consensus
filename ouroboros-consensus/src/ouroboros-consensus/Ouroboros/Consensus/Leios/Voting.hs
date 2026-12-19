{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Voting for endorser blocks, with the BLS keys of the node's credentials.
--
-- The node votes for an endorser block once the window to vote opens, if then:
--
-- * the node has all of the endorser block;
-- * the tip of its selection announces it;
-- * the node accepted that announcement within L_hdr after the election slot
--   began, and saw no other announcement of the election;
-- * one of its keys holds a seat in the election;
-- * its transactions apply to the ledger state of the announcing block;
-- * every certified endorser block being fetched has been acquired;
-- * the window has not closed.
--
-- An endorser block is validated as soon as it is complete and the tip announces it,
-- rather than once the window opens, so that the vote is most likely ready
-- before the window closes.
-- Validating stops once the tip announces another block or the window closes.
-- What it validated goes into the LeiosTxCache when it stops, so that
-- validating it again only reapplies it.
module Ouroboros.Consensus.Leios.Voting
  ( VotingEnv (..)
  , TraceLeiosVoting (..)
  , NotVotedReason (..)
  , runLeiosVoting
  ) where

import Cardano.Crypto.DSIGN (signDSIGN)
import Cardano.Crypto.Leios
  ( LeiosSeatId
  , LeiosSigningKey
  , deriveLeiosVerificationKey
  , getLeiosSeatId
  )
import Cardano.Ledger.BaseTypes (unboundRational)
import Cardano.Prelude (whenM)
import Control.Applicative (empty, (<|>))
import qualified Control.Concurrent.Class.MonadSTM as LazySTM
import Control.Monad (forever, guard, unless, void, when)
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.Monad.Except (ExceptT (..), runExcept, runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Control.ResourceRegistry (forkLinkedThread, withRegistry)
import Control.Tracer (Tracer, traceWith)
import Data.Foldable (asum, for_)
import Data.Functor ((<&>))
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (SJust))
import Data.Proxy (Proxy (..))
import Data.Time (NominalDiffTime)
import Data.Traversable (for)
import Data.Void (Void)
import Ouroboros.Consensus.Block
  ( BlockProtocol
  , BlockSupportsLeios (..)
  , BlockSupportsProtocol (..)
  , ConvertRawHash
  , RealPoint
  , SlotNo
  , ValidateEndorserBlockError (..)
  , ValidationInfo (..)
  , ValidationResult (..)
  , ValidationSummary (..)
  , WhetherContinue (..)
  , blockSlot
  , headerRealPoint
  , realPointHash
  , realPointToPoint
  )
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( RelativeTime
  , SystemTime (..)
  , addRelTime
  , diffRelTime
  )
import Ouroboros.Consensus.Config (TopLevelConfig, configBlock, configLedger)
import Ouroboros.Consensus.Forecast (forecastFor)
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory (..))
import qualified Ouroboros.Consensus.HardFork.History as HardFork
import Ouroboros.Consensus.Ledger.Abstract (LedgerConfig, LedgerState)
import Ouroboros.Consensus.Ledger.Extended (ledgerState)
import Ouroboros.Consensus.Ledger.SupportsMempool (VersionWord16)
import Ouroboros.Consensus.Ledger.SupportsProtocol (LedgerSupportsProtocol, ledgerViewForecastAt)
import Ouroboros.Consensus.Leios.AnnounceState
  ( AnnounceState
  , acceptedAnnouncementAge
  , isEquivocated
  )
import Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , LeiosLedgerView (..)
  , LeiosProtocol (..)
  )
import Ouroboros.Consensus.Leios.TxCache.API
  ( LandedTx (..)
  , LeiosTxCache (..)
  , TxState (..)
  )
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint (..)
  , LeiosVote (..)
  , RankingBlockHash
  , SerialisedEndorserBlock (..)
  , milliseconds32ToNominalDiffTime
  , toRankingBlockHash
  )
import Ouroboros.Consensus.Leios.VoteState (AddVoteResult (..), VoteState, addVote)
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.State
  ( AcceptedVote (..)
  , VoteWindow (..)
  , leiosVoteWindow
  )
import Ouroboros.Consensus.Storage.ChainDB.API (ChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Storage.LedgerDB.Forker (ReadOnlyForker (..))
import Ouroboros.Consensus.Storage.LeiosDB.API (LeiosDbHandle, LeiosDbReader (..), withReader)
import Ouroboros.Consensus.Util.EarlyExit (exitEarly, withEarlyExit)
import Ouroboros.Consensus.Util.IOLike
  ( DiffTime
  , IOLike
  , MonadMonotonicTime (..)
  , STM
  , atomically
  , check
  , diffTime
  , retry
  )
import Ouroboros.Consensus.Util.Time (nominalDelay)
import qualified Ouroboros.Network.AnchoredFragment as AF
import Ouroboros.Network.Protocol.LocalStateQuery.Type (Target (..))

-- | What the node's voter needs.
data VotingEnv m blk = MkVotingEnv
  { votingConfig :: TopLevelConfig blk
  , votingChainDB :: ChainDB m blk
  , votingLeiosDb :: LeiosDbHandle m
  , votingTxCache :: LeiosTxCache m () VersionWord16
  -- ^ Which transactions the node validated already, and under which major
  -- protocol version.
  , votingAnnounceState :: AnnounceState m blk
  , votingVoteState :: VoteState m blk
  , votingSystemTime :: SystemTime m
  , votingTracer :: Tracer m TraceLeiosVoting
  , votingSubscribeAcquiredEbTxs :: m (STM m LeiosPoint)
  -- ^ Subscribe to the points whose transactions the node acquires from now on.
  , votingHasAllCertifiedClosures :: STM m Bool
  -- ^ Whether all certified endorser block closures being fetched are acquired.
  -- A vote waits for this without concluding its round, so acquiring the last
  -- missing closure before the window closes can still release the vote.
  }

-- | What the voter traces.
data TraceLeiosVoting
  = -- | The node started validating the endorser block of its current vote
    -- round.
    TraceLeiosEbValidating !LeiosPoint
  | -- | The node applied the transactions of an endorser block, and may vote
    -- for it.
    TraceLeiosEbValidated !LeiosPoint ValidationSummary DiffTime
  | -- | A transaction of the endorser block the node validates validated, in
    -- full or reapplied.
    TraceLeiosEbTxValidated !LeiosPoint !ValidationInfo
  | -- | The node voted for the endorser block of an announcement.
    TraceLeiosVoted !LeiosPoint LeiosVote
  | TraceLeiosNotVoted !LeiosPoint NotVotedReason
  deriving Show

-- | Why the node did not vote for an endorser block.
data NotVotedReason
  = -- | The node has no ledger view of the election slot, or it has no Leios.
    NoLeiosLedgerView
  | -- | None of the node's BLS keys holds a seat in the election.
    NotOnCommittee
  | -- | The node accepted no announcement of the block from a peer within
    -- L_hdr after the election slot began.
    NotAccepted
  | -- | The node accepted the announcement of the block this long after the
    -- election slot began, later than L_hdr.
    AnnouncedLate !NominalDiffTime
  | -- | The tip of the node's selection did not announce the block by the end
    -- of the window to vote.
    TipDoesNotAnnounce
  | -- | The node holds no body of the block after all.
    BodyUnavailable
  | -- | The node does not hold all transactions of the block after all.
    TxsUnavailable
  | -- | The block is not one to vote for.
    EbInvalid !ValidateEndorserBlockError
  | -- | The node saw another announcement of the election.
    Equivocated
  | -- | The window to vote closed before the node was ready to.
    TooLate
  | -- | The node's 'VoteState' did not add the node's own vote.
    VoteNotAdded !AddVoteResult
  | -- | The node had voted for an endorser block of this slot or a later one,
    -- so it votes in no election before the given slot.
    Superseded !SlotNo
  deriving (Eq, Show)

-- | Vote with the keys the node holds for each endorser block whose
-- transactions it acquires from now on, once it holds some.
--
-- The keeper of the vote rounds and the voter run in two linked threads. The
-- keeper makes current the round of the block the tip announces, which the tip
-- moving or another endorser block arriving can change, and the voter hands
-- back each round it concluded. The current round's slot never
-- decreases, and the node votes at most once in an election, so it never votes
-- for competing blocks.
--
-- An exception of the ledger while validating is a bug, and takes the node
-- down.
runLeiosVoting ::
  ( IOLike m
  , SI.MonadTimer m
  , LedgerSupportsProtocol blk
  , BlockSupportsLeios blk
  , HasHardForkHistory blk
  , ConvertRawHash blk
  ) =>
  VotingEnv m blk ->
  -- | The BLS keys the node holds
  STM m [LeiosSigningKey] ->
  m Void
runLeiosVoting env keys = do
  -- Many nodes never hold any.
  atomically $ keys >>= check . not . null
  acquired <- votingSubscribeAcquiredEbTxs env
  currentVar <- LazySTM.newTVarIO Nothing
  withRegistry $ \registry -> do
    _ <- forkLinkedThread registry "LeiosVoting.voter" $ voteInCurrentRounds env currentVar
    keepVoteRounds env keys acquired currentVar

-- | Keep a vote round per acquired endorser block until its window closes, and
-- make current the round of the block the tip announces, if there is one for
-- it, the voter has not concluded it, and its slot is not below the floor.
keepVoteRounds ::
  forall m blk.
  ( IOLike m
  , SI.MonadTimer m
  , LedgerSupportsProtocol blk
  , HasHardForkHistory blk
  ) =>
  VotingEnv m blk ->
  -- | The BLS keys the node holds
  STM m [LeiosSigningKey] ->
  -- | The next acquired endorser block
  STM m LeiosPoint ->
  LazySTM.TVar m (Maybe (CurrentRound m blk)) ->
  m Void
keepVoteRounds env keys acquired currentVar =
  go Map.empty 0
 where
  MkVotingEnv
    { votingConfig
    , votingChainDB
    , votingAnnounceState
    , votingSystemTime
    } = env

  -- The vote rounds, and the slot below which no round becomes current.
  go :: Map LeiosPoint (VoteRound m) -> SlotNo -> m Void
  go rounds slotFloor =
    atomically
      ( roundConcluded
          <|> windowEnded rounds slotFloor
          <|> (EbTxsAcquired <$> acquired)
          <|> currentRoundChanged rounds slotFloor
      )
      >>= \case
        -- No other vote in this slot, nor in an earlier one.
        RoundConcluded point -> go rounds (max slotFloor (pointSlotNo point + 1))
        WindowEnded point unconcluded -> do
          for_ unconcluded $ traceNotVoted env point
          go (Map.delete point rounds) slotFloor
        EbTxsAcquired point
          | Map.member point rounds -> go rounds slotFloor
          | otherwise ->
              atomically keys >>= \case
                -- Nothing to vote with.
                [] -> go rounds slotFloor
                keys' -> do
                  immLedger <- atomically $ ChainDB.getImmutableLedger votingChainDB
                  let lcfg = configLedger votingConfig
                  newVoteRound votingSystemTime lcfg keys' (pointSlotNo point) (ledgerState immLedger)
                    >>= \case
                      Left reason -> do
                        traceNotVoted env point reason
                        go rounds slotFloor
                      Right voteRound -> go (Map.insert point voteRound rounds) slotFloor
        CurrentRoundChanged wanted ->
          go rounds (maybe slotFloor (max slotFloor . pointSlotNo) wanted)

  -- The voter decided to vote in the current round, which is current no longer.
  roundConcluded =
    LazySTM.readTVar currentVar >>= \case
      Just MkCurrentRound{currentPoint, currentRound} -> do
        votes <- LazySTM.readTMVar (voteRoundVotes currentRound)
        guard (not (null votes))
        LazySTM.writeTVar currentVar Nothing
        pure (RoundConcluded currentPoint)
      Nothing -> empty

  -- A round's window closed, and why the node did not vote in it, unless the
  -- voter concluded it.
  windowEnded rounds slotFloor =
    asum
      [ do
          voteRoundClosing
          unconcluded <- LazySTM.isEmptyTMVar voteRoundVotes
          WindowEnded point
            <$> if unconcluded then Just <$> endedReason slotFloor point else pure Nothing
      | (point, MkVoteRound{voteRoundClosing, voteRoundVotes}) <- Map.toList rounds
      ]

  endedReason slotFloor point
    | pointSlotNo point < slotFloor = pure (Superseded slotFloor)
    | otherwise =
        announcedBy env point >>= \case
          Nothing -> pure TipDoesNotAnnounce
          Just announcing ->
            maybe NotAccepted (const TooLate)
              <$> acceptedAnnouncementAge votingAnnounceState announcing

  -- Either the tip or the vote rounds change which round is current.
  currentRoundChanged rounds slotFloor = do
    wanted <-
      tipAnnouncement votingConfig votingChainDB >>= \case
        Just (point, announcing)
          | pointSlotNo point >= slotFloor
          , Just voteRound <- Map.lookup point rounds -> do
              unconcluded <- LazySTM.isEmptyTMVar (voteRoundVotes voteRound)
              pure $ MkCurrentRound point announcing voteRound <$ guard unconcluded
        _ -> pure Nothing
    current <- LazySTM.readTVar currentVar
    if fmap currentKey wanted == fmap currentKey current
      then empty
      else do
        LazySTM.writeTVar currentVar wanted
        pure (CurrentRoundChanged (currentPoint <$> wanted))

-- | Work on the current vote round, one after the other: validate its endorser
-- block, and vote once the window opens, unless the round is current no
-- longer before. Report back when the round is concluded.
voteInCurrentRounds ::
  forall m blk.
  ( IOLike m
  , SI.MonadTimer m
  , BlockSupportsLeios blk
  , BlockSupportsProtocol blk
  , ConvertRawHash blk
  ) =>
  VotingEnv m blk ->
  LazySTM.TVar m (Maybe (CurrentRound m blk)) ->
  m Void
voteInCurrentRounds env currentVar =
  withReader votingLeiosDb $ \reader ->
    forever $
      awaitCurrent >>= voteIn reader
 where
  MkVotingEnv
    { votingConfig
    , votingChainDB
    , votingLeiosDb
    , votingTxCache
    , votingAnnounceState
    , votingVoteState
    , votingSystemTime
    , votingTracer
    , votingHasAllCertifiedClosures
    } = env

  -- The current round, unless the voter concluded it before the keeper made
  -- another current.
  awaitCurrent =
    atomically $
      LazySTM.readTVar currentVar >>= \case
        Just current -> do
          LazySTM.isEmptyTMVar (voteRoundVotes current.currentRound) >>= check
          pure current
        Nothing -> retry

  isCurrent current =
    (Just (currentKey current) ==) . fmap currentKey <$> LazySTM.readTVar currentVar

  currentNoLonger current = isCurrent current >>= check . not

  voteIn reader current =
    runExceptT (attemptToVote reader current) >>= \case
      Left NoLongerCurrent -> pure ()
      Left (Decline reason) -> do
        traceNotVoted env current.currentPoint reason
        atomically $ LazySTM.putTMVar (voteRoundVotes current.currentRound) []
      Right votes -> for_ votes $ castVote current

  castVote MkCurrentRound{currentPoint, currentRound} vote = do
    traceWith votingTracer (TraceLeiosVoted currentPoint vote)
    added <-
      addVote votingVoteState votingSystemTime $
        acceptVote currentPoint currentRound vote
    case added of
      Added{} -> pure ()
      _ -> traceNotVoted env currentPoint (VoteNotAdded added)

  -- Vote in the round with every key that holds a seat in its election, one
  -- step after the other, stopping at the first that rules the vote out.
  attemptToVote :: LeiosDbReader m -> CurrentRound m blk -> ExceptT NotVoted m [LeiosVote]
  attemptToVote
    reader
    current@MkCurrentRound
      { currentPoint
      , currentAnnouncing
      , currentRound
      } = do
      -- If not already, wait for the announcement already arriving, indicated
      -- by having an age for it.
      let waitForAnnouncementAge =
            acceptedAnnouncementAge votingAnnounceState currentAnnouncing
              >>= maybe retry pure
      age <-
        ExceptT . atomically $
          (Left NoLongerCurrent <$ currentNoLonger current)
            <|> (Right <$> waitForAnnouncementAge)
      when (age > currentRound.voteRoundLHdr) $
        throwError (Decline (AnnouncedLate age))

      -- Check whether already equivocated
      whenM (lift . atomically $ isEquivocated votingAnnounceState currentAnnouncing) $
        throwError (Decline Equivocated)

      -- Validate the endorser block on the ledger state of the block that
      -- announced it, one transaction at a time, until the round is current no
      -- longer: when the tip moves on, or the keeper closes the round at the
      -- end of its window.
      lift $ traceWith votingTracer (TraceLeiosEbValidating currentPoint)
      -- Load EB from disk
      serialisedEb <- do
        body <- lookupEbBody reader currentPoint `stopMaybe` Decline BodyUnavailable
        txs <- lookupEbClosure reader currentPoint `stopMaybe` Decline TxsUnavailable
        pure $ MkSerialisedEndorserBlock body txs
      -- Acquire ledger state, load UTxOs and (re-)validate all transactions
      start <- lift getMonotonicTime
      MkValidationResult{validationError, validationSummary} <-
        withForkerOnCurrent current $ \forker -> do
          extLedger <- atomically $ roforkerGetLedgerState forker
          validateEndorserBlock
            (configLedger votingConfig)
            (roforkerReadTables forker)
            lookupTxCache
            (onTxValidated current)
            serialisedEb
            (ledgerState extLedger)
      end <- lift getMonotonicTime
      -- No matter how validation ended, record validated txs so they can be
      -- reapplied next time.
      lift $ recordTxCache currentPoint validationSummary
      case validationError of
        Just ValidationStopped -> throwError NoLongerCurrent
        Just err -> throwError $ Decline (EbInvalid err)
        Nothing ->
          lift . traceWith votingTracer $
            TraceLeiosEbValidated currentPoint validationSummary (end `diffTime` start)

      -- Wait for the voting window to open
      windowOpens <- lift $ waitUntil votingSystemTime currentRound.voteRoundWindow.voteFrom
      ExceptT . atomically $
        (Left NoLongerCurrent <$ currentNoLonger current)
          <|> (Right <$> windowOpens)

      -- Decide on the votes while the round is still current, so the keeper
      -- raises the floor before it makes another round current. Keep waiting
      -- while a certified closure is missing, rechecking equivocation too,
      -- since it may arrive during that wait.
      let rbHash = toRankingBlockHash (Proxy @blk) (realPointHash currentAnnouncing)
          votes = [signVote key seat rbHash | (key, seat) <- currentRound.voteRoundSeats]
      ExceptT . atomically $
        (Left NoLongerCurrent <$ currentNoLonger current)
          <|> do
            equivocated <- isEquivocated votingAnnounceState currentAnnouncing
            if equivocated
              then pure $ Left (Decline Equivocated)
              else do
                votingHasAllCertifiedClosures >>= check
                Right votes <$ LazySTM.putTMVar (voteRoundVotes currentRound) votes

  -- Go on validating the round's endorser block while the round is current.
  onTxValidated current@MkCurrentRound{currentPoint} info = do
    traceWith votingTracer (TraceLeiosEbTxValidated currentPoint info)
    stillCurrent <- atomically (isCurrent current)
    pure $ if stillCurrent then ContinueValidating else StopValidating

  -- The size counts only arrival bytes, which the voter ignores.
  recordTxCache point MkValidationSummary{summaryProtocolVersion, summaryApplied} =
    unless (IntMap.null summaryApplied) . void $
      insertLandedTxs
        votingTxCache
        point
        [ MkLandedTx off txHash 0 (TxValidated summaryProtocolVersion)
        | (off, txHash) <- IntMap.toList summaryApplied
        ]

  -- With a forker on the ledger state of the block that announced the round's
  -- endorser block. Without one the selection moved off that block, so the tip
  -- moved on too.
  withForkerOnCurrent MkCurrentRound{currentAnnouncing} k =
    ExceptT
      . fmap (maybe (Left NoLongerCurrent) Right)
      . withEarlyExit
      . ChainDB.withReadOnlyForkerAtPoint
        votingChainDB
        (SpecificPoint (realPointToPoint currentAnnouncing))
      $ \case
        Left _ -> exitEarly
        Right x -> lift $ k x

  lookupTxCache protocolVersion txHashes =
    withLookupTx votingTxCache $ \lookupTx ->
      for txHashes $ fmap (== SJust (TxValidated protocolVersion)) . lookupTx

-- | Why the node did not vote for an endorser block.
traceNotVoted :: Monad m => VotingEnv m blk -> LeiosPoint -> NotVotedReason -> m ()
traceNotVoted MkVotingEnv{votingTracer} point reason =
  traceWith votingTracer (TraceLeiosNotVoted point reason)

-- | The block that announced the endorser block, if it is the tip of the
-- selection.
announcedBy ::
  (IOLike m, BlockSupportsProtocol blk) =>
  VotingEnv m blk -> LeiosPoint -> STM m (Maybe (RealPoint blk))
announcedBy MkVotingEnv{votingConfig, votingChainDB} point =
  tipAnnouncement votingConfig votingChainDB <&> \case
    Just (announced, announcing) | announced == point -> Just announcing
    _ -> Nothing

-- | The Leios ledger view of an election slot, forecast from a ledger state,
-- and when the slot begins.
forecastElectionView ::
  forall blk mk.
  (LedgerSupportsProtocol blk, HasHardForkHistory blk) =>
  LedgerConfig blk ->
  SlotNo ->
  LedgerState blk mk ->
  Maybe (LeiosLedgerView, RelativeTime)
forecastElectionView lcfg slot st = do
  view <-
    either (const Nothing) Just . runExcept $
      forecastFor (ledgerViewForecastAt lcfg st) slot
  leiosView <- getLeiosLedgerView (Proxy @(BlockProtocol blk)) view
  (onset, _slotLength) <-
    either (const Nothing) Just $
      HardFork.runQuery (HardFork.slotToWallclock slot) (hardForkSummary lcfg st)
  pure (leiosView, onset)

-- | The vote round of an election slot, if one of these keys holds a seat in
-- it.
newVoteRound ::
  (IOLike m, SI.MonadTimer m, LedgerSupportsProtocol blk, HasHardForkHistory blk) =>
  SystemTime m ->
  LedgerConfig blk ->
  [LeiosSigningKey] ->
  SlotNo ->
  LedgerState blk mk ->
  m (Either NotVotedReason (VoteRound m))
newVoteRound systemTime lcfg keys slot st = runExceptT $ do
  (view, onset) <-
    maybe (throwError NoLeiosLedgerView) pure (forecastElectionView lcfg slot st)
  let MkLeiosLedgerView{llvCommittee, llvAnnouncementPeriod, llvVotePeriod} = view
      window = leiosVoteWindow view onset
      seats =
        [ (key, seat)
        | key <- keys
        , Just seat <- [getLeiosSeatId (deriveLeiosVerificationKey key) llvCommittee]
        ]
  when (null seats) $ throwError NotOnCommittee
  closing <-
    lift . waitUntil systemTime $
      addRelTime (milliseconds32ToNominalDiffTime llvVotePeriod) (voteFrom window)
  votes <- lift LazySTM.newEmptyTMVarIO
  pure
    MkVoteRound
      { voteRoundView = view
      , voteRoundWindow = window
      , voteRoundSeats = seats
      , voteRoundLHdr = milliseconds32ToNominalDiffTime llvAnnouncementPeriod
      , voteRoundClosing = closing
      , voteRoundVotes = votes
      }

-- | The block the tip of the selection announces, if any.
tipAnnouncement ::
  forall m blk.
  (IOLike m, BlockSupportsProtocol blk) =>
  TopLevelConfig blk ->
  ChainDB m blk ->
  STM m (Maybe (LeiosPoint, RealPoint blk))
tipAnnouncement cfg chainDB = do
  chain <- ChainDB.getCurrentChain chainDB
  pure $ case AF.head chain of
    Right tip
      | Just ann <-
          getLeiosAnnouncement (Proxy @(BlockProtocol blk)) (validateView (configBlock cfg) tip) ->
          Just (MkLeiosPoint (blockSlot tip) (announcementEbHash ann), headerRealPoint tip)
    _ -> Nothing

-- | A transaction that blocks until a moment, and not at all once it passed.
waitUntil ::
  (IOLike m, SI.MonadTimer m) =>
  SystemTime m -> RelativeTime -> m (STM m ())
waitUntil systemTime at = do
  now <- systemTimeCurrent systemTime
  passed <- SI.registerDelay (nominalDelay (diffRelTime at now))
  pure (LazySTM.readTVar passed >>= check)

-- | A vote round for an endorser block the node acquired, worked out once its
-- transactions arrived.
data VoteRound m = MkVoteRound
  { voteRoundView :: !LeiosLedgerView
  , voteRoundWindow :: !VoteWindow
  , voteRoundSeats :: ![(LeiosSigningKey, LeiosSeatId)]
  -- ^ The seats the node's keys hold.
  , voteRoundLHdr :: !NominalDiffTime
  , voteRoundClosing :: !(STM m ())
  -- ^ Blocks until the window to vote ends.
  , voteRoundVotes :: !(LazySTM.TMVar m [LeiosVote])
  -- ^ The votes the voter cast, once it concluded the round.
  }

-- | The vote round of the block the tip announces, which the keeper and the
-- voter share.
data CurrentRound m blk = MkCurrentRound
  { currentPoint :: !LeiosPoint
  , currentAnnouncing :: !(RealPoint blk)
  -- ^ The block that announced it.
  , currentRound :: !(VoteRound m)
  }

-- | What tells one current round from another.
currentKey :: CurrentRound m blk -> (LeiosPoint, RealPoint blk)
currentKey MkCurrentRound{currentPoint, currentAnnouncing} = (currentPoint, currentAnnouncing)

-- | What happened, for the keeper of the vote rounds to react to.
data Event
  = -- | The voter voted in the vote round.
    RoundConcluded !LeiosPoint
  | -- | The window of the vote round closed, and why the node did not vote in
    -- it, unless the voter concluded the round.
    WindowEnded !LeiosPoint !(Maybe NotVotedReason)
  | -- | The node acquired the transactions of an endorser block.
    EbTxsAcquired !LeiosPoint
  | -- | The current round is now that of this block, or none.
    CurrentRoundChanged !(Maybe LeiosPoint)

-- | Why the voter stopped working on the current round before it voted.
data NotVoted
  = -- | The node does not vote in the round, for this reason.
    Decline !NotVotedReason
  | -- | The round is current no longer: the tip moved on, or the window closed.
    NoLongerCurrent

-- | Sign a vote for an announcement in a seat.
signVote :: LeiosSigningKey -> LeiosSeatId -> RankingBlockHash -> LeiosVote
signVote key seat rbHash =
  MkLeiosVote
    { voteAnnouncingRbHash = rbHash
    , voteSeatId = seat
    , voteSignature = signDSIGN () rbHash key
    }

-- | A vote of the node in the election of an endorser block, as the vote state
-- keeps it.
acceptVote :: LeiosPoint -> VoteRound m -> LeiosVote -> AcceptedVote
acceptVote MkLeiosPoint{pointSlotNo} MkVoteRound{voteRoundView, voteRoundWindow} vote =
  MkAcceptedVote
    { acceptedVote = vote
    , voteElectionSlot = pointSlotNo
    , voteCommittee = llvCommittee voteRoundView
    , acceptedQuorum = unboundRational (llvQuorumStakeThreshold voteRoundView)
    , voteWindow = voteRoundWindow
    }

-- | The value of the action, or stop with the reason.
stopMaybe :: Monad m => m (Maybe a) -> e -> ExceptT e m a
stopMaybe action reason = lift action >>= maybe (throwError reason) pure
