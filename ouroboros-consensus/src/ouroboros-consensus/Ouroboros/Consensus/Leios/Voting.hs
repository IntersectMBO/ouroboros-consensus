{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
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
-- * the window has not closed.
--
-- An endorser block is validated as soon as it is complete and the tip announces it,
-- rather than once the window opens, which leaves the window to the vote.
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
import Control.Applicative (empty, (<|>))
import qualified Control.Concurrent.Class.MonadSTM as LazySTM
import Control.Monad (forever, guard, unless, void, when)
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.Monad.Except (ExceptT, runExcept, runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Control.ResourceRegistry (forkLinkedThread, withRegistry)
import Control.Tracer (Tracer, traceWith)
import Data.Foldable (asum, for_)
import Data.Functor ((<&>))
import qualified Data.IntMap.Strict as IntMap
import Data.List (partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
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
  }

-- | What the voter traces.
data TraceLeiosVoting
  = -- | The node started validating the endorser block of its current vote
    -- round.
    TraceLeiosEbValidating !LeiosPoint
  | -- | The node applied the transactions of an endorser block, and may vote
    -- for it.
    TraceLeiosEbValidated !LeiosPoint ValidationSummary DiffTime
  | -- | The node is about to apply the next transaction of the endorser block
    -- it validates.
    TraceLeiosEbTxApplying !LeiosPoint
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
  | -- | The node had already moved on to the election of this slot or a later
    -- one, or had voted in this block's election.
    Superseded !SlotNo
  deriving (Eq, Show)

-- | Vote with these keys for each endorser block whose transactions the node
-- acquires from now on.
--
-- The keeper of the vote rounds and the voter run in two linked threads, which
-- share only the current vote round: the round of the block the tip announces.
-- The tip moving or another endorser block arriving can change it, and the
-- voter reports back when it concluded a round. The current round's slot never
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
  [LeiosSigningKey] ->
  m Void
runLeiosVoting env keys = do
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
  [LeiosSigningKey] ->
  -- | The next acquired endorser block
  STM m LeiosPoint ->
  LazySTM.TVar m (Maybe (CurrentRound blk)) ->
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
        RoundConcluded point voted ->
          go
            (Map.adjust (\voteRound -> voteRound{voteRoundConcluded = True}) point rounds)
            -- No other vote in this election.
            (if voted then max slotFloor (pointSlotNo point + 1) else slotFloor)
        WindowEnded point unconcluded -> do
          for_ unconcluded $ traceNotVoted env point
          go (Map.delete point rounds) slotFloor
        EbTxsAcquired point
          | Map.member point rounds -> go rounds slotFloor
          | otherwise -> do
              immLedger <- atomically $ ChainDB.getImmutableLedger votingChainDB
              let lcfg = configLedger votingConfig
              case seatedElection lcfg keys (pointSlotNo point) (ledgerState immLedger) of
                Left reason -> do
                  traceNotVoted env point reason
                  go rounds slotFloor
                Right election -> do
                  closing <- delayUntil votingSystemTime (electionEnds election)
                  go (Map.insert point (MkVoteRound election closing False) rounds) slotFloor
        CurrentRoundChanged wanted ->
          go rounds (maybe slotFloor (max slotFloor . pointSlotNo) wanted)

  -- The voter concluded the current round, which is current no longer.
  roundConcluded =
    LazySTM.readTVar currentVar >>= \case
      Just MkCurrentRound{currentPoint, currentVoted = Just voted} -> do
        LazySTM.writeTVar currentVar Nothing
        pure (RoundConcluded currentPoint voted)
      _ -> empty

  -- A round's window closed, and why the node did not vote in it, unless the
  -- voter concluded it.
  windowEnded rounds slotFloor =
    asum
      [ do
          LazySTM.readTVar voteRoundClosing >>= check
          WindowEnded point
            <$> if voteRoundConcluded then pure Nothing else Just <$> endedReason slotFloor point
      | (point, MkVoteRound{voteRoundClosing, voteRoundConcluded}) <- Map.toList rounds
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
    announced <- tipAnnouncement votingConfig votingChainDB
    let wanted = do
          (point, announcing) <- announced
          MkVoteRound{voteRoundElection, voteRoundConcluded} <- Map.lookup point rounds
          guard (pointSlotNo point >= slotFloor && not voteRoundConcluded)
          pure (MkCurrentRound point announcing voteRoundElection Nothing)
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
  LazySTM.TVar m (Maybe (CurrentRound blk)) ->
  m Void
voteInCurrentRounds env currentVar =
  forever $
    awaitCurrent >>= voteIn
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
    } = env

  awaitCurrent =
    atomically $
      LazySTM.readTVar currentVar >>= \case
        Just current@MkCurrentRound{currentVoted = Nothing} -> pure current
        _ -> retry

  isCurrent current =
    (Just (currentKey current) ==) . fmap currentKey <$> LazySTM.readTVar currentVar

  currentNoLonger current = isCurrent current >>= check . not

  voteIn current@MkCurrentRound{currentPoint, currentAnnouncing, currentElection} = do
    accepted <-
      atomically $
        (Nothing <$ currentNoLonger current)
          <|> ( Just
                  <$> ( acceptedAnnouncementAge votingAnnounceState currentAnnouncing
                          >>= maybe retry pure
                      )
              )
    for_ accepted $ \age ->
      -- The announcement must have arrived within L_hdr, with no other
      -- announcement of the election.
      if age > electionLHdr currentElection
        then notVoted current (AnnouncedLate age)
        else do
          equivocated <- atomically $ isEquivocated votingAnnounceState currentAnnouncing
          if equivocated
            then notVoted current Equivocated
            else
              validate current >>= \case
                NoLongerCurrent -> pure ()
                NotValid reason -> notVoted current reason
                Valid summary duration -> do
                  traceWith votingTracer (TraceLeiosEbValidated currentPoint summary duration)
                  opens <- delayUntil votingSystemTime (voteFrom (electionWindow currentElection))
                  windowOpened <-
                    atomically $
                      (False <$ currentNoLonger current)
                        <|> (True <$ (LazySTM.readTVar opens >>= check))
                  when windowOpened $
                    castVotes current >>= \case
                      Left reason -> notVoted current reason
                      Right votes -> do
                        for_ votes $ traceWith votingTracer . TraceLeiosVoted currentPoint
                        conclude current True

  notVoted current@MkCurrentRound{currentPoint} reason = do
    traceNotVoted env currentPoint reason
    conclude current False

  -- Written whatever the variable holds by now: the keeper takes the
  -- conclusion first, then makes current again whatever round it should.
  conclude current voted =
    atomically $
      LazySTM.writeTVar currentVar $
        Just current{currentVoted = Just voted}

  -- Validate the round's endorser block on the ledger state of the block that
  -- announced it, one transaction at a time, until the round is current no
  -- longer: when the tip moves on, or the keeper closes the round at the end of
  -- its window.
  validate :: CurrentRound blk -> m ValidationOutcome
  validate current@MkCurrentRound{currentPoint, currentAnnouncing} = do
    traceWith votingTracer (TraceLeiosEbValidating currentPoint)
    fmap (either NotValid id) . withReader votingLeiosDb $ \reader -> runExceptT $ do
      body <- lookupEbBody reader currentPoint ?>= BodyUnavailable
      txs <- lookupEbClosure reader currentPoint ?>= TxsUnavailable
      -- Without a forker the selection moved off the announcing block
      -- meanwhile, so the tip moved on too.
      lift . fmap (fromMaybe NoLongerCurrent) . withForkerAt currentAnnouncing $ \forker -> do
        extLedger <- atomically $ roforkerGetLedgerState forker
        start <- getMonotonicTime
        validated <-
          validateEndorserBlock
            (configLedger votingConfig)
            (roforkerReadTables forker)
            lookupTxCache
            (recordTxCache currentPoint)
            (whetherContinue current)
            (MkSerialisedEndorserBlock body txs)
            (ledgerState extLedger)
        end <- getMonotonicTime
        pure $ case validated of
          Left ValidationStopped -> NoLongerCurrent
          Left err -> NotValid (EbInvalid err)
          Right summary -> Valid summary (end `diffTime` start)

  -- Go on validating the round's endorser block while the round is current.
  whetherContinue current@MkCurrentRound{currentPoint} = do
    stillCurrent <- atomically (isCurrent current)
    if stillCurrent
      then ContinueValidating <$ traceWith votingTracer (TraceLeiosEbTxApplying currentPoint)
      else pure StopValidating

  -- The size counts only arrival bytes, which the voter ignores.
  recordTxCache point protocolVersion validated =
    void $
      insertLandedTxs
        votingTxCache
        point
        [ MkLandedTx off txHash 0 (TxValidated protocolVersion)
        | (off, txHash) <- IntMap.toList validated
        ]

  -- Nothing if the point is no longer in the LedgerDB.
  withForkerAt announcing k =
    withEarlyExit $
      ChainDB.withReadOnlyForkerAtPoint votingChainDB (SpecificPoint (realPointToPoint announcing)) $
        either (const exitEarly) (lift . k)

  lookupTxCache protocolVersion txHashes =
    withLookupTx votingTxCache $ \lookupTx ->
      for txHashes $ fmap (== SJust (TxValidated protocolVersion)) . lookupTx

  -- Vote in the round with every key that holds a seat in its election.
  castVotes :: CurrentRound blk -> m (Either NotVotedReason [LeiosVote])
  castVotes
    MkCurrentRound
      { currentPoint
      , currentAnnouncing
      , currentElection = MkElection{electionView, electionWindow, electionSeats}
      } = runExceptT $ do
      stillAnnounces <-
        lift . atomically $ (Just currentAnnouncing ==) <$> announcedBy env currentPoint
      unless stillAnnounces $ throwError TipDoesNotAnnounce
      equivocated <- lift . atomically $ isEquivocated votingAnnounceState currentAnnouncing
      when equivocated $ throwError Equivocated

      results <- lift $ for electionSeats $ \(key, seat) -> do
        let rbHash = toRankingBlockHash (Proxy @blk) (realPointHash currentAnnouncing)
            vote = signVote key seat rbHash
        (,) vote
          <$> addVote
            votingVoteState
            votingSystemTime
            MkAcceptedVote
              { acceptedVote = vote
              , voteElectionSlot = pointSlotNo currentPoint
              , voteCommittee = llvCommittee electionView
              , acceptedQuorum = unboundRational (llvQuorumStakeThreshold electionView)
              , voteWindow = electionWindow
              }
      -- The vote state keeps one vote per seat and election slot, besides the
      -- keeper's floor.
      case partition (isAdded . snd) results of
        ([], (_, result) : _) -> throwError (VoteNotAdded result)
        (added, _) -> pure (map fst added)

  isAdded = \case
    Added{} -> True
    _ -> False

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

-- | The election of a slot, if one of these keys holds a seat in it.
seatedElection ::
  (LedgerSupportsProtocol blk, HasHardForkHistory blk) =>
  LedgerConfig blk ->
  [LeiosSigningKey] ->
  SlotNo ->
  LedgerState blk mk ->
  Either NotVotedReason Election
seatedElection lcfg keys slot st = do
  (view, onset) <- maybe (Left NoLeiosLedgerView) Right (forecastElectionView lcfg slot st)
  let election = mkElection keys view onset
  when (null (electionSeats election)) $ Left NotOnCommittee
  pure election

-- | What the voter needs of an election, with the seats these keys hold.
mkElection :: [LeiosSigningKey] -> LeiosLedgerView -> RelativeTime -> Election
mkElection keys view onset =
  MkElection
    { electionView = view
    , electionWindow = window
    , electionSeats =
        [ (key, seat)
        | key <- keys
        , Just seat <- [getLeiosSeatId (deriveLeiosVerificationKey key) llvCommittee]
        ]
    , electionLHdr = milliseconds32ToNominalDiffTime llvAnnouncementPeriod
    , electionEnds = addRelTime (milliseconds32ToNominalDiffTime llvVotePeriod) (voteFrom window)
    }
 where
  MkLeiosLedgerView{llvCommittee, llvAnnouncementPeriod, llvVotePeriod} = view
  window = leiosVoteWindow view onset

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

-- | A variable that turns true at a moment, at once if it passed.
delayUntil ::
  (IOLike m, SI.MonadTimer m) =>
  SystemTime m -> RelativeTime -> m (LazySTM.TVar m Bool)
delayUntil systemTime at = do
  now <- systemTimeCurrent systemTime
  SI.registerDelay (nominalDelay (diffRelTime at now))

-- | What the voter needs of an election, worked out once its endorser block arrives.
data Election = MkElection
  { electionView :: !LeiosLedgerView
  , electionWindow :: !VoteWindow
  , electionSeats :: ![(LeiosSigningKey, LeiosSeatId)]
  -- ^ The seats the node's keys hold.
  , electionLHdr :: !NominalDiffTime
  , electionEnds :: !RelativeTime
  -- ^ The end of the window to vote.
  }

-- | A vote round for an endorser block the node acquired, as the keeper
-- keeps it.
data VoteRound m = MkVoteRound
  { voteRoundElection :: !Election
  , voteRoundClosing :: !(LazySTM.TVar m Bool)
  -- ^ Turns true at 'electionEnds'.
  , voteRoundConcluded :: !Bool
  -- ^ Whether the voter voted in the round, or decided not to.
  }

-- | The vote round of the block the tip announces, which the keeper and the
-- voter share.
data CurrentRound blk = MkCurrentRound
  { currentPoint :: !LeiosPoint
  , currentAnnouncing :: !(RealPoint blk)
  -- ^ The block that announced it.
  , currentElection :: !Election
  , currentVoted :: !(Maybe Bool)
  -- ^ Whether the voter voted, once it concluded the round.
  }

-- | What tells one current round from another.
currentKey :: CurrentRound blk -> (LeiosPoint, RealPoint blk)
currentKey MkCurrentRound{currentPoint, currentAnnouncing} = (currentPoint, currentAnnouncing)

-- | What happened, for the keeper of the vote rounds to react to.
data Event
  = -- | The voter concluded the vote round, and whether it voted.
    RoundConcluded !LeiosPoint !Bool
  | -- | The window of the vote round closed, and why the node did not vote in
    -- it, unless the voter concluded the round.
    WindowEnded !LeiosPoint !(Maybe NotVotedReason)
  | -- | The node acquired the transactions of an endorser block.
    EbTxsAcquired !LeiosPoint
  | -- | The current round is now that of this block, or none.
    CurrentRoundChanged !(Maybe LeiosPoint)

-- | How validating the current round's endorser block ended.
data ValidationOutcome
  = -- | And how long validating took.
    Valid !ValidationSummary !DiffTime
  | NotValid !NotVotedReason
  | -- | The tip no longer announces the block, so the round is current no longer.
    NoLongerCurrent

-- | Sign a vote for an announcement in a seat.
signVote :: LeiosSigningKey -> LeiosSeatId -> RankingBlockHash -> LeiosVote
signVote key seat rbHash =
  MkLeiosVote
    { voteAnnouncingRbHash = rbHash
    , voteSeatId = seat
    , voteSignature = signDSIGN () rbHash key
    }

-- | The value of the action, or stop with the reason.
(?>=) :: Monad m => m (Maybe a) -> e -> ExceptT e m a
action ?>= reason = lift action >>= maybe (throwError reason) pure
