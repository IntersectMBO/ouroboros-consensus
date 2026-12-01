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
  , ValidationSummary (..)
  , runLeiosVoting
  ) where

import Cardano.Crypto.DSIGN (deriveVerKeyDSIGN, signDSIGN)
import Cardano.Crypto.Leios (LeiosSeatId, LeiosSigningKey, getLeiosSeatId, leiosSignContext)
import Cardano.Ledger.BaseTypes (unboundRational)
import Control.Applicative (empty, (<|>))
import qualified Control.Concurrent.Class.MonadSTM as LazySTM
import Control.Monad (mfilter, unless, void, when)
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.Monad.Except (ExceptT (..), runExcept, runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Control.Tracer (Tracer, traceWith)
import Data.Foldable (asum, for_)
import Data.Functor ((<&>))
import Data.List (partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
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
  , EbValidation (..)
  , RealPoint
  , SlotNo
  , ValidateEndorserBlockError (..)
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
  , PackedEndorserBlock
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
import Ouroboros.Consensus.Util.IOLike
  ( DiffTime
  , IOLike
  , MonadMonotonicTime (..)
  , STM
  , atomically
  , bracket
  , check
  , diffTime
  , evaluate
  , retry
  )
import Ouroboros.Consensus.Util.Time (nominalDelay)
import Ouroboros.Consensus.Util.TimeBoundedLoop (iterateUntilOrTimeout)
import qualified Ouroboros.Network.AnchoredFragment as AF
import qualified Ouroboros.Network.Protocol.LocalStateQuery.Type as LSQ

-- | What the node's voter needs.
data VotingEnv m blk = MkVotingEnv
  { votingConfig :: TopLevelConfig blk
  , votingChainDB :: ChainDB m blk
  , votingLeiosDb :: LeiosDbHandle m
  , votingTxCache :: LeiosTxCache m () VersionWord16 PackedEndorserBlock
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
    TraceLeiosEbValidated !LeiosPoint ValidationSummary
  | -- | The node applied the next transaction of the endorser block it
    -- validates.
    TraceLeiosEbTxApplied !LeiosPoint
  | -- | The node voted for the endorser block of an announcement.
    TraceLeiosVoted LeiosVote
  | TraceLeiosNotVoted !LeiosPoint NotVotedReason
  deriving Show

-- | What validating a valid endorser block took.
data ValidationSummary = MkValidationSummary
  { summaryReapplied :: !Int
  -- ^ How many transactions were validated before, so only reapplied.
  , summaryValidated :: !Int
  -- ^ How many transactions were validated in full.
  , summaryDuration :: !DiffTime
  -- ^ How long validating took, from reading the ledger tables to the last
  -- transaction.
  }
  deriving (Eq, Show)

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
-- One thread keeps a vote round open for each acquired endorser block until
-- its window closes. The current round is that of the block the tip announces;
-- the tip moving or another endorser block arriving can change it. The voter
-- validates the current round's endorser block one transaction at a time,
-- until the round is current no longer or its window closes, and votes once the
-- window opens. The current round's slot never decreases, and the node votes at
-- most once in an election, so it never votes for competing blocks.
--
-- An exception of the ledger while validating is a bug, and takes the node
-- down.
runLeiosVoting ::
  forall m blk.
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
  acquired <- votingSubscribeAcquiredEbTxs
  let go voter =
        -- What happened next. A change of the announced round goes before
        -- the current round's next stage.
        atomically
          ( voteWindowEnded voter
              <|> (EbTxsAcquired <$> acquired)
              <|> currentRoundChanged voter
              <|> currentRoundReady voter
          )
          >>= step voter
          >>= go
  go MkVoter{voterRounds = Map.empty, voterFloor = 0, voterCurrentRound = Nothing}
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
    , votingSubscribeAcquiredEbTxs
    } = env

  lcfg = configLedger votingConfig

  voteWindowEnded MkVoter{voterRounds, voterFloor} =
    asum
      [ do
          LazySTM.readTVar voteRoundClosing >>= check
          NotVoted point <$> endedReason voterFloor point
      | (point, MkVoteRound{voteRoundClosing}) <- Map.toList voterRounds
      ]

  endedReason voterFloor point
    | pointSlotNo point < voterFloor = pure (Superseded voterFloor)
    | otherwise =
        announcedBy point >>= \case
          Nothing -> pure TipDoesNotAnnounce
          Just announcing ->
            maybe NotAccepted (const TooLate)
              <$> acceptedAnnouncementAge votingAnnounceState announcing

  -- The current round is that of the block the tip announces, if the voter
  -- has one for it and has not moved past its slot. Either the tip or the vote rounds
  -- change which one that is.
  currentRoundChanged MkVoter{voterRounds, voterFloor, voterCurrentRound} = do
    announced <- tipAnnouncement votingConfig votingChainDB
    let wanted =
          mfilter
            (\(point, _) -> Map.member point voterRounds && pointSlotNo point >= voterFloor)
            announced
    if fmap fst wanted == fmap currentPoint voterCurrentRound
      then empty
      else pure (CurrentRoundChanged wanted)

  -- The current round is ready for its next stage: its announcement was accepted, or
  -- the window to vote for it opened.
  currentRoundReady MkVoter{voterRounds, voterCurrentRound} = case voterCurrentRound of
    Just current@MkCurrentRound{currentPoint, currentAnnouncing, currentStage}
      | Just MkVoteRound{voteRoundElection} <- Map.lookup currentPoint voterRounds ->
          case currentStage of
            AwaitingAcceptance ->
              CurrentRoundAccepted current voteRoundElection
                <$> (acceptedAnnouncementAge votingAnnounceState currentAnnouncing >>= maybe retry pure)
            AwaitingWindow opens -> do
              LazySTM.readTVar opens >>= check
              pure (CurrentRoundWindowOpened current voteRoundElection)
    _ -> empty

  step :: Voter m blk -> Event m blk -> m (Voter m blk)
  step voter@MkVoter{voterRounds, voterFloor} = \case
    EbTxsAcquired point
      | Map.member point voterRounds -> pure voter
      | otherwise -> do
          immLedger <- atomically $ ChainDB.getImmutableLedger votingChainDB
          case seatedElection lcfg keys (pointSlotNo point) (ledgerState immLedger) of
            Left reason -> do
              traceNotVoted point reason
              pure voter
            Right election -> do
              closing <- delayUntil votingSystemTime (electionEnds election)
              pure voter{voterRounds = Map.insert point (MkVoteRound election closing) voterRounds}
    NotVoted point reason -> notVoted point reason voter
    CurrentRoundChanged Nothing -> pure voter{voterCurrentRound = Nothing}
    CurrentRoundChanged (Just (point, announcing)) ->
      pure
        voter
          { voterCurrentRound = Just (MkCurrentRound point announcing AwaitingAcceptance)
          , voterFloor = max voterFloor (pointSlotNo point)
          }
    CurrentRoundAccepted current@MkCurrentRound{currentPoint = point, currentAnnouncing} election age
      -- The announcement must have arrived within L_hdr, with no other
      -- announcement of the election.
      | age > electionLHdr election -> notVoted point (AnnouncedLate age) voter
      | otherwise -> do
          equivocated <- atomically $ isEquivocated votingAnnounceState currentAnnouncing
          if equivocated
            then notVoted point Equivocated voter
            else
              validateCurrentRound current election >>= \case
                NoLongerCurrent -> pure voter{voterCurrentRound = Nothing}
                NotValid reason -> notVoted point reason voter
                Valid summary -> do
                  traceWith votingTracer (TraceLeiosEbValidated point summary)
                  opens <- delayUntil votingSystemTime (voteFrom (electionWindow election))
                  pure voter{voterCurrentRound = Just current{currentStage = AwaitingWindow opens}}
    CurrentRoundWindowOpened current@MkCurrentRound{currentPoint = point} election ->
      castVotes current election >>= \case
        Left reason -> notVoted point reason voter
        Right votes -> do
          for_ votes $ traceWith votingTracer . TraceLeiosVoted
          pure $
            closeVoteRound
              point
              -- No other vote in this election.
              voter{voterFloor = max voterFloor (pointSlotNo point + 1)}

  notVoted point reason voter = do
    traceNotVoted point reason
    pure $ closeVoteRound point voter

  traceNotVoted point reason = traceWith votingTracer (TraceLeiosNotVoted point reason)

  -- Validate the current round's endorser block on the ledger state of the
  -- block that announced it,
  -- one transaction at a time, until the tip moves on or the window closes.
  validateCurrentRound :: CurrentRound m blk -> Election -> m ValidationOutcome
  validateCurrentRound MkCurrentRound{currentPoint = point, currentAnnouncing = announcing} MkElection{electionEnds} = do
    traceWith votingTracer (TraceLeiosEbValidating point)
    start <- getMonotonicTime
    started <- withReader votingLeiosDb $ \reader -> runExceptT $ do
      body <- lift (lookupEbBody reader point) >>= (?>= BodyUnavailable)
      txs <- lift (lookupEbClosure reader point) >>= (?>= TxsUnavailable)
      lift $ withForkerAt announcing $ \forker -> do
        extLedger <- atomically $ roforkerGetLedgerState forker
        validateEndorserBlock
          lcfg
          (roforkerReadTables forker)
          lookupTxCache
          (MkSerialisedEndorserBlock body txs)
          (ledgerState extLedger)
    case started of
      Left reason -> pure (NotValid reason)
      -- The selection moved off the announcing block meanwhile, so the tip
      -- moved on too.
      Right Nothing -> pure NoLongerCurrent
      Right (Just steps) -> do
        now <- systemTimeCurrent votingSystemTime
        (MkProgress{progressValidated, progressOutcome}, _steps, _done) <-
          iterateUntilOrTimeout
            (nominalDelay (diffRelTime electionEnds now))
            (isJust . progressOutcome)
            advance
            (MkProgress steps [] (MkValidationSummary 0 0 0) Nothing)
        -- One write however validating ended, so that validating the block
        -- again only reapplies these. The size counts only arrival bytes,
        -- which the voter ignores.
        unless (null progressValidated) $
          void $
            insertLandedTxs votingTxCache point progressValidated
        end <- getMonotonicTime
        pure $ case fromMaybe (NotValid TooLate) progressOutcome of
          Valid summary -> Valid summary{summaryDuration = end `diffTime` start}
          outcome -> outcome
   where
    advance progress@MkProgress{progressSteps, progressValidated, progressSummary = summary} = do
      stillAnnounces <- atomically $ (Just announcing ==) <$> announcedBy point
      if not stillAnnounces
        then pure progress{progressOutcome = Just NoLongerCurrent}
        else do
          next <- evaluate progressSteps
          case next of
            EbTxReapplied{} -> traceWith votingTracer (TraceLeiosEbTxApplied point)
            EbTxValidated{} -> traceWith votingTracer (TraceLeiosEbTxApplied point)
            _ -> pure ()
          pure $ case next of
            EbTxReapplied rest ->
              progress
                { progressSteps = rest
                , progressSummary = summary{summaryReapplied = summaryReapplied summary + 1}
                }
            EbTxValidated protocolVersion off txHash rest ->
              progress
                { progressSteps = rest
                , progressValidated = MkLandedTx off txHash 0 (TxValidated protocolVersion) : progressValidated
                , progressSummary = summary{summaryValidated = summaryValidated summary + 1}
                }
            EbAllTxsApplied -> progress{progressOutcome = Just (Valid summary)}
            EbRejected err -> progress{progressOutcome = Just (NotValid (EbInvalid err))}

  withForkerAt at k =
    bracket
      (ChainDB.openReadOnlyForkerAtPoint votingChainDB (LSQ.SpecificPoint (realPointToPoint at)))
      (either (const (pure ())) roforkerClose)
      (either (const (pure Nothing)) (fmap Just . k))

  lookupTxCache protocolVersion txHashes =
    withLookupTx votingTxCache $ \lookupTx ->
      for txHashes $ fmap (== SJust (TxValidated protocolVersion)) . lookupTx

  -- Vote in the current round with every key that holds a seat in its election.
  castVotes :: CurrentRound m blk -> Election -> m (Either NotVotedReason [LeiosVote])
  castVotes
    MkCurrentRound
      { currentPoint = point@MkLeiosPoint{pointSlotNo = slot}
      , currentAnnouncing = announcing
      }
    MkElection{electionView, electionWindow, electionSeats} = runExceptT $ do
      stillAnnounces <- stm $ (Just announcing ==) <$> announcedBy point
      unless stillAnnounces $ throwError TipDoesNotAnnounce
      equivocated <- stm $ isEquivocated votingAnnounceState announcing
      when equivocated $ throwError Equivocated

      results <- lift $ for electionSeats $ \(key, seat) -> do
        let vote = signVote key seat (toRankingBlockHash (Proxy @blk) (realPointHash announcing))
        (,) vote
          <$> addVote
            votingVoteState
            votingSystemTime
            MkAcceptedVote
              { acceptedVote = vote
              , voteElectionSlot = slot
              , voteCommittee = llvCommittee electionView
              , acceptedQuorum = unboundRational (llvQuorumStakeThreshold electionView)
              , voteWindow = electionWindow
              }
      -- The vote state keeps one vote per seat and election slot, besides the
      -- voter's floor.
      case partition ((== Added) . snd) results of
        ([], (_, result) : _) -> throwError (VoteNotAdded result)
        (added, _) -> pure (map fst added)

  stm = lift . atomically

  -- The tip of the selection, if it announces the block.
  announcedBy point =
    tipAnnouncement votingConfig votingChainDB <&> \case
      Just (announced, announcing) | announced == point -> Just announcing
      _ -> Nothing

-- | Close the vote round, and drop it as the current round if it is.
closeVoteRound :: LeiosPoint -> Voter m blk -> Voter m blk
closeVoteRound point voter@MkVoter{voterRounds, voterCurrentRound} =
  voter
    { voterRounds = Map.delete point voterRounds
    , voterCurrentRound = mfilter ((/= point) . currentPoint) voterCurrentRound
    }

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
        , Just seat <- [getLeiosSeatId (deriveVerKeyDSIGN key) llvCommittee]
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
      | Just ann <- getLeiosAnnouncement (Proxy @(BlockProtocol blk)) (validateView (configBlock cfg) tip) ->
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

-- | The voter's state between events.
data Voter m blk = MkVoter
  { voterRounds :: !(Map LeiosPoint (VoteRound m))
  -- ^ A vote round per acquired endorser block, until its window closes.
  , voterFloor :: !SlotNo
  -- ^ No vote round below this slot becomes current.
  , voterCurrentRound :: !(Maybe (CurrentRound m blk))
  -- ^ The vote round of the block the tip announces, if any.
  }

-- | A vote round for an endorser block the node acquired.
data VoteRound m = MkVoteRound
  { voteRoundElection :: !Election
  , voteRoundClosing :: !(LazySTM.TVar m Bool)
  -- ^ Turns true at 'electionEnds'.
  }

-- | The vote round the voter works on: that of the block the tip announces,
-- and the block that announced it.
data CurrentRound m blk = MkCurrentRound
  { currentPoint :: !LeiosPoint
  , currentAnnouncing :: !(RealPoint blk)
  , currentStage :: !(RoundStage m)
  }

-- | What the current round waits for next.
data RoundStage m
  = -- | The node to accept its announcement, to validate it.
    AwaitingAcceptance
  | -- | The window to vote to open, as its endorser block is valid. The variable
    -- turns true then.
    AwaitingWindow !(LazySTM.TVar m Bool)

-- | What happened, for the voter to react to.
data Event m blk
  = -- | The node acquired the transactions of an endorser block.
    EbTxsAcquired !LeiosPoint
  | -- | The node will not vote for the block, and why.
    NotVoted !LeiosPoint !NotVotedReason
  | -- | The current round is now that of this block, which the tip announces,
    -- or none.
    CurrentRoundChanged !(Maybe (LeiosPoint, RealPoint blk))
  | -- | The node accepted the current round's announcement this long after its
    -- election slot began.
    CurrentRoundAccepted !(CurrentRound m blk) !Election !NominalDiffTime
  | -- | The window to vote in the current round opened.
    CurrentRoundWindowOpened !(CurrentRound m blk) !Election

-- | How validating the current round's endorser block ended.
data ValidationOutcome
  = Valid !ValidationSummary
  | NotValid !NotVotedReason
  | -- | The tip no longer announces the block, so the round is current no longer.
    NoLongerCurrent

-- | Validating the current round's endorser block so far.
data Progress = MkProgress
  { progressSteps :: EbValidation
  -- ^ The steps left, the next one not yet taken.
  , progressValidated :: ![LandedTx () VersionWord16]
  -- ^ The transactions validated in full, for the tx cache.
  , progressSummary :: !ValidationSummary
  , progressOutcome :: !(Maybe ValidationOutcome)
  }

-- | Sign a vote for an announcement in a seat.
signVote :: LeiosSigningKey -> LeiosSeatId -> RankingBlockHash -> LeiosVote
signVote key seat rbHash =
  MkLeiosVote
    { voteAnnouncingRbHash = rbHash
    , voteSeatId = seat
    , voteSignature = signDSIGN leiosSignContext rbHash key
    }

-- | The value, or stop with the reason.
(?>=) :: Monad m => Maybe a -> e -> ExceptT e m a
Nothing ?>= reason = throwError reason
Just x ?>= _ = pure x
