{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Voting for endorser blocks, with the BLS keys of the node's credentials.
--
-- For each fully acquired EB that is announced by the current selection's tip,
-- the node attempts to vote. It only makes one attempt at a time. Each enforces
-- the Linear Leios voting rules, many---but not all---via the Ledger's
-- /Endorser Block rebuilder/ entrypoint.
module Ouroboros.Consensus.Leios.Voting
  ( VotingEnv (..)
  , TraceLeiosVoting (..)
  , NotVotedReason (..)
  , runLeiosVoting
  ) where

import Cardano.Crypto.DSIGN (deriveVerKeyDSIGN, signDSIGN)
import Cardano.Crypto.Leios (LeiosSeatId, LeiosSigningKey, getLeiosSeatId, leiosSignContext)
import Cardano.Ledger.BaseTypes (unboundRational)
import Control.Applicative ((<|>))
import qualified Control.Concurrent.Class.MonadSTM as LazySTM
import Control.Monad (unless, void, when)
import qualified Control.Monad.Class.MonadTimer.SI as SI
import Control.Monad.Except (ExceptT (..), runExcept, runExceptT, throwError)
import Control.Monad.Primitive (PrimState)
import Control.Monad.Trans.Class (lift)
import Control.Tracer (Tracer, traceWith)
import Data.Bifunctor (first)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (SJust))
import Data.Primitive.MutVar (MutVar, modifyMutVar', newMutVar, readMutVar, writeMutVar)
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
  , RecordTxCache
  , SlotNo
  , ValidateEndorserBlockError (..)
  , ValidationSummary (..)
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
  ( IOLike
  , MonadAsync (waitSTM, withAsync)
  , MonadDelay (threadDelay)
  , STM
  , atomically
  , bracket
  , check
  , labelThisThread
  , retry
  )
import Ouroboros.Consensus.Util.Time (nominalDelay)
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
  = -- | The node applied the transactions of an endorser block, and may vote
    -- for it.
    TraceLeiosEbValidated !LeiosPoint !ValidationSummary
  | -- | The node voted for the endorser block of an announcement.
    TraceLeiosVoted !LeiosVote
  | TraceLeiosNotVoted !LeiosPoint !NotVotedReason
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
-- The outer loop remembers acquired endorser blocks and runs one scoped attempt
-- for the block the tip announces, cancelling and waiting for that attempt
-- before starting another. Successful votes advance the floor past their slot,
-- and the node votes at most once in an election, so it never votes for competing
-- blocks. The inner loop concurrently reacts to EB closure acquisitions.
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
  nextAcquisition <- votingSubscribeAcquiredEbTxs
  -- One worker appends at a time. After joining it, the coordinator flushes
  -- and clears this reusable buffer before starting another worker.
  pending <- newMutVar []
  -- \* A map entry is inserted by a closure acquisition that could lead to a
  --   vote. We cannot avoid maintaining state that accumulates these
  --   acquisition events, because the closure might arrive before the node
  --   selects its announcing RB as a tip.
  --
  -- \* A map entry is deleted by pruning and/or when the corresponding
  --   'attemptToVote' returns a value.
  varReadyLeiosPoints <- LazySTM.newTVarIO (Map.empty :: Map LeiosPoint ElectionView)
  runLeiosVotingWorker env keys nextAcquisition pending varReadyLeiosPoints
 where
  MkVotingEnv
    { votingSubscribeAcquiredEbTxs
    } = env

-- | Helper definiton for 'runLeiosVoting'
runLeiosVotingWorker ::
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
  STM m LeiosPoint ->
  MutVar (PrimState m) [LandedTx () VersionWord16] ->
  LazySTM.TVar m (Map LeiosPoint ElectionView) ->
  m Void
runLeiosVotingWorker env keys nextAcquisition pending varReadyLeiosPoints =
  outerLoop (0 :: SlotNo)
 where
  MkVotingEnv
    { votingAnnounceState
    , votingConfig
    , votingChainDB
    , votingTxCache
    , votingVoteState
    , votingSystemTime
    , votingTracer
    } = env

  lcfg = configLedger votingConfig

  -- Try voting for LeiosPoints at or above the floor set by successful votes.
  --
  -- At most one attempt at a time.
  outerLoop :: SlotNo -> m Void
  outerLoop voterFloor = do
    (target@(point, announcing), electionView) <-
      innerLoopUntil (blockUntilAnAttemptCanStart voterFloor)
    -- Set an alarm for when this attempt should stop.
    now <- systemTimeCurrent votingSystemTime
    alarm <- SI.registerDelay (nominalDelay (diffRelTime (electionEnds electionView) now))
    outcome <-
      withAsync
        ( do
            labelThisThread "LeiosVoting.attemptToVote"
            attemptToVote env recordTxCache point announcing electionView
        )
        $ \worker ->
          innerLoopUntil $
            ( do
                LazySTM.readTVar alarm >>= check
                pure (Just (Left TooLate))
            )
              <|> ( do
                      isEquivocated votingAnnounceState announcing >>= check
                      pure (Just (Left Equivocated))
                  )
              <|> (Nothing <$ blockUntilSelectionChanged target)
              -- Note that worker completion (both 'Left' or 'Right') is the
              -- /last/ stopping condition checked here.
              <|> (Just <$> waitSTM worker)
    -- Flushing and clearing the buffer is safe: the previous worker cannot
    -- still be running, and the next worker has not been spawned yet.
    flushTxCache point
    outerLoop =<< case outcome of
      Nothing -> pure voterFloor
      Just prepared -> do
        result <- case prepared of
          Left reason -> pure (Left reason)
          Right acceptedVotes -> do
            -- Because of the left-bias of @<|>@, note that cancellation checks
            -- take priority over prepared votes. Changes after those checks can
            -- still race with this insertion here; we accept that very brief
            -- race.
            results <- for acceptedVotes $ \accepted ->
              (,) (acceptedVote accepted)
                <$> addVote votingVoteState votingSystemTime accepted
            -- Note that reloading the node's credentials always resets the
            -- @voterFloor@, even if (some of) the credentials are the
            -- same. 'VoteState' survives the reload and rejects another vote
            -- from the same seat and election slot, even if @voterFloor@ failed
            -- to suppress a redundant vote. In other words: @voterFloor@ is an
            -- optimization to avoid doing validation work that might yield an
            -- equivocating vote, and the 'VoteState' is robust backstop for
            -- when the optimization fails to fire.
            pure $ case partition ((== Added) . snd) (NE.toList results) of
              ([], (_, result) : _) -> Left (VoteNotAdded result)
              (added, _) -> Right (map fst added)
        either (traceNotVoted point) (mapM_ (traceWith votingTracer . TraceLeiosVoted)) result
        -- A successful vote rules out this slot and all older slots.
        let nextFloor = either (const voterFloor) (const (pointSlotNo point + 1)) result
        atomically $ do
          ready <- LazySTM.readTVar varReadyLeiosPoints
          let remaining =
                Map.dropWhileAntitone ((< nextFloor) . pointSlotNo) $
                  Map.delete point ready
          when (Map.size remaining /= Map.size ready) $
            LazySTM.writeTVar varReadyLeiosPoints remaining
        pure nextFloor

  -- Repeatedly react to closure acquisitions until the given STM action is
  -- unblocked.
  innerLoopUntil :: forall a. STM m a -> m a
  innerLoopUntil stop = do
    event <-
      atomically $
        (Right <$> stop)
          <|> (Left <$> nextAcquisition)
    case event of
      Right result -> pure result
      Left point -> do
        -- Prune just before inserting
        now <- systemTimeCurrent votingSystemTime
        let notYetClosed = (now <) . electionEnds
        atomically $ do
          elections <- LazySTM.readTVar varReadyLeiosPoints
          -- There is small (stochastic) upper bound on how many voting
          -- windows haven't already ended, so the linear filter is not too
          -- expensive.
          let unexpired = Map.filter notYetClosed elections
          when (Map.size unexpired /= Map.size elections) $
            LazySTM.writeTVar varReadyLeiosPoints unexpired
        immLedger <- atomically $ ChainDB.getImmutableLedger votingChainDB
        case electionViewOf lcfg keys (pointSlotNo point) (ledgerState immLedger) of
          Left reason -> traceNotVoted point reason
          Right electionView -> do
            when (notYetClosed electionView) $ do
              atomically $ LazySTM.modifyTVar' varReadyLeiosPoints (Map.insert point electionView)
        innerLoopUntil stop

  blockUntilAnAttemptCanStart voterFloor = do
    target@(point, _announcing) <- readTipAnnouncement votingConfig votingChainDB >>= maybe retry pure
    check (pointSlotNo point >= voterFloor)
    electionViews <- LazySTM.readTVar varReadyLeiosPoints
    electionView <- maybe retry pure $ Map.lookup point electionViews
    pure (target, electionView)

  blockUntilSelectionChanged target = do
    current <- readTipAnnouncement votingConfig votingChainDB
    check (current /= Just target)

  traceNotVoted point reason = traceWith votingTracer (TraceLeiosNotVoted point reason)

  -- The LeiosDB holds the endorser block at its point, so each of its transactions
  -- landed there. The size counts only arrival bytes, which the voter ignores.
  recordTxCache protocolVersion off txHash =
    let tx = MkLandedTx off txHash 0 (TxValidated protocolVersion)
     in tx `seq` modifyMutVar' pending (tx :)

  flushTxCache point = do
    completed <- readMutVar pending
    unless (null completed) $ do
      void $ insertLandedTxs votingTxCache point (reverse completed)
      writeMutVar pending []

{-------------------------------------------------------------------------------
 How to attempt one vote
-------------------------------------------------------------------------------}

-- | Prepare votes for the block with every key that holds a seat in its election.
--
-- Preparation failures leave via 'throwError', and the cheap checks come
-- first, so a block the node would not vote for is never validated. The
-- loop cancels this once the window ends or the node's selection moves on.
attemptToVote ::
  forall m blk.
  ( IOLike m
  , BlockSupportsProtocol blk
  , BlockSupportsLeios blk
  , ConvertRawHash blk
  ) =>
  VotingEnv m blk ->
  RecordTxCache m ->
  LeiosPoint ->
  RealPoint blk ->
  ElectionView ->
  m (Either NotVotedReason (NonEmpty AcceptedVote))
attemptToVote
  env
  recordTxCache
  point@MkLeiosPoint{pointSlotNo = slot}
  announcing
  MkElectionView{electionView, electionWindow, electionSeats, electionLHdr} = runExceptT $ do
    do
      -- The announcement must have arrived within L_hdr, with no other
      -- announcement of the election.
      age <-
        lift $ atomically $ acceptedAnnouncementAge votingAnnounceState announcing >>= maybe retry pure
      when (age > electionLHdr) $ throwError (AnnouncedLate age)
      -- This validation work may be expensive, but recall that it is
      -- interruptible if the loop decides this attempt is no longer worthwhile.
      summary <-
        ExceptT $
          validateAcquiredEb lcfg votingChainDB votingLeiosDb votingTxCache recordTxCache point announcing
      lift $ traceWith votingTracer (TraceLeiosEbValidated point summary)
    lift $ do
      -- Don't vote before the voting window opens.
      now <- systemTimeCurrent votingSystemTime
      threadDelay (nominalDelay (diffRelTime (voteFrom electionWindow) now))
    for electionSeats $ \(key, seat) -> do
      let
        rbHash = toRankingBlockHash (Proxy @blk) (realPointHash announcing)
        vote =
          MkLeiosVote
            { voteAnnouncingRbHash = rbHash
            , voteSeatId = seat
            , voteSignature = signDSIGN leiosSignContext rbHash key
            }
      pure $!
        MkAcceptedVote
          { acceptedVote = vote
          , voteElectionSlot = slot
          , voteCommittee = llvCommittee electionView
          , acceptedQuorum = unboundRational (llvQuorumStakeThreshold electionView)
          , voteWindow = electionWindow
          }
   where
    MkVotingEnv
      { votingConfig
      , votingChainDB
      , votingLeiosDb
      , votingTxCache
      , votingAnnounceState
      , votingSystemTime
      , votingTracer
      } = env

    lcfg = configLedger votingConfig

-- | Validate an endorser block on the ledger state of the
-- block that announced it. Yields how many transactions it reapplied, and how
-- many it validated in full.
validateAcquiredEb ::
  forall m blk b.
  (IOLike m, BlockSupportsLeios blk) =>
  LedgerConfig blk ->
  ChainDB m blk ->
  LeiosDbHandle m ->
  LeiosTxCache m () VersionWord16 b ->
  RecordTxCache m ->
  LeiosPoint ->
  -- | The block that announced it
  RealPoint blk ->
  m (Either NotVotedReason ValidationSummary)
validateAcquiredEb lcfg chainDB leiosDb txCache recordTxCache point announcing =
  -- NOTE if the performance savings are determined to matter, this reader
  -- should be safe to reuse among the worker threads, since they do not run
  -- _concurrently_.
  withReader leiosDb $ \reader -> runExceptT $ do
    body <- lift (lookupEbBody reader point) >>= (?>= BodyUnavailable)
    txs <- lift (lookupEbClosure reader point) >>= (?>= TxsUnavailable)
    ExceptT $ withForkerAt (realPointToPoint announcing) $ \case
      -- The selection moved off the announcing block meanwhile.
      Nothing -> pure (Left TipDoesNotAnnounce)
      Just forker -> do
        extLedger <- atomically $ roforkerGetLedgerState forker
        -- NOTE that unexpected exceptions from the ledger code propagate, just
        -- as in ChainSel (when it is validating txs in an RB).
        first EbInvalid
          <$> validateEndorserBlock
            lcfg
            (roforkerReadTables forker)
            lookupTxCache
            recordTxCache
            (MkSerialisedEndorserBlock body txs)
            (ledgerState extLedger)
 where
  withForkerAt at k =
    bracket
      (ChainDB.openReadOnlyForkerAtPoint chainDB (LSQ.SpecificPoint at))
      (either (const (pure ())) roforkerClose)
      (k . either (const Nothing) Just)

  lookupTxCache protocolVersion txHashes =
    withLookupTx txCache $ \lookupTx -> for txHashes $ fmap (== SJust (TxValidated protocolVersion)) . lookupTx

-- | The value, or stop with the reason.
(?>=) :: Monad m => Maybe a -> e -> ExceptT e m a
Nothing ?>= reason = throwError reason
Just x ?>= _ = pure x

{-------------------------------------------------------------------------------
 Auxiliaries
-------------------------------------------------------------------------------}

-- | What the voter needs of an election, worked out once its endorser block arrives.
data ElectionView = MkElectionView
  { electionView :: !LeiosLedgerView
  , electionWindow :: !VoteWindow
  , electionSeats :: !(NonEmpty (LeiosSigningKey, LeiosSeatId))
  -- ^ The seats the node's keys hold.
  , electionLHdr :: !NominalDiffTime
  , electionEnds :: !RelativeTime
  -- ^ The end of the window to vote.
  }

-- | What the voter needs of the election of a slot, if the node can vote in
-- it with these keys.
electionViewOf ::
  forall blk mk.
  (LedgerSupportsProtocol blk, HasHardForkHistory blk) =>
  LedgerConfig blk ->
  [LeiosSigningKey] ->
  SlotNo ->
  LedgerState blk mk ->
  Either NotVotedReason ElectionView
electionViewOf lcfg keys slot st = do
  ledgerView <-
    first (const NoLeiosLedgerView) . runExcept $
      forecastFor (ledgerViewForecastAt lcfg st) slot
  view <-
    maybe (Left NoLeiosLedgerView) Right $
      getLeiosLedgerView (Proxy @(BlockProtocol blk)) ledgerView
  (onset, _slotLength) <-
    first (const NoLeiosLedgerView) $
      HardFork.runQuery (HardFork.slotToWallclock slot) (hardForkSummary lcfg st)
  let
    MkLeiosLedgerView{llvCommittee, llvAnnouncementPeriod, llvVotePeriod} = view
    window = leiosVoteWindow view onset
  case nonEmpty
    [ (key, seat)
    | key <- keys
    , Just seat <- [getLeiosSeatId (deriveVerKeyDSIGN key) llvCommittee]
    ] of
    Nothing -> Left NotOnCommittee
    Just seats ->
      pure
        MkElectionView
          { electionView = view
          , electionWindow = window
          , electionSeats = seats
          , electionLHdr = milliseconds32ToNominalDiffTime llvAnnouncementPeriod
          , electionEnds = addRelTime (milliseconds32ToNominalDiffTime llvVotePeriod) (voteFrom window)
          }

-- | The block the tip of the selection announces, if any.
readTipAnnouncement ::
  forall m blk.
  (IOLike m, BlockSupportsProtocol blk) =>
  TopLevelConfig blk ->
  ChainDB m blk ->
  STM m (Maybe (LeiosPoint, RealPoint blk))
readTipAnnouncement cfg chainDB = do
  chain <- ChainDB.getCurrentChain chainDB
  pure $ case AF.head chain of
    Right tip
      | Just ann <- getLeiosAnnouncement (Proxy @(BlockProtocol blk)) (validateView (configBlock cfg) tip) ->
          Just (MkLeiosPoint (blockSlot tip) (announcementEbHash ann), headerRealPoint tip)
    _ -> Nothing
