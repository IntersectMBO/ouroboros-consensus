{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Adaptive endorsements: endorse less after announcements miss their
-- quorum, and creep back to the full capacity while they make it.
--
-- Each announcement that reached its quorum adds a step back to the
-- endorser-block capacity, which the forge applies when it prepares a block.
-- Only one whose next block came late enough to certify it can miss the
-- quorum, and each that did cuts the capacity by a factor.
--
-- The cut is deep and the recovery gradual, because a missed quorum loses a
-- whole endorser block while too small a one loses a share of it.
module Ouroboros.Consensus.Leios.AdaptiveEndorsements
  ( LeiosAdaptiveEbConfig (..)
  , defaultLeiosAdaptiveEbConfig
  , stepAdaptiveEb
  , TraceLeiosAdaptiveEb (..)
  , runAdaptiveEndorsements
  ) where

import Control.Monad.Except (runExcept)
import Control.Tracer (Tracer, traceWith)
import Data.Either (isRight)
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import Data.Void (Void)
import Ouroboros.Consensus.Block
  ( BlockProtocol
  , ChainHash (..)
  , ConvertRawHash
  , Header
  , HeaderHash
  , SlotNo
  , WithOrigin (..)
  , headerHash
  , headerPrevHash
  )
import Ouroboros.Consensus.Config (TopLevelConfig, configConsensus, configLedger)
import Ouroboros.Consensus.Forecast (forecastFor)
import Ouroboros.Consensus.HeaderValidation
  ( annTipHash
  , annTipSlotNo
  , headerStateChainDep
  , headerStateTip
  )
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerState, headerState, ledgerState)
import Ouroboros.Consensus.Ledger.SupportsProtocol (LedgerSupportsProtocol, ledgerViewForecastAt)
import Ouroboros.Consensus.Ledger.Tables (EmptyMK)
import Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , LeiosProtocol (..)
  )
import Ouroboros.Consensus.Leios.Types (LeiosPoint (..), toRankingBlockHash)
import Ouroboros.Consensus.Leios.VoteState (VoteState, getCertificate)
import Ouroboros.Consensus.Protocol.Abstract (ConsensusProtocol (..))
import Ouroboros.Consensus.Storage.ChainDB.API (ChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.AnchoredFragment (AnchoredFragment)
import qualified Ouroboros.Network.AnchoredFragment as AF

-- | How the endorser-block capacity follows missed quorums.
data LeiosAdaptiveEbConfig = MkLeiosAdaptiveEbConfig
  { aebDecrease :: !Double
  -- ^ The factor a missed quorum scales the capacity by, in @(0, 1)@.
  , aebIncrease :: !Double
  -- ^ The share of the protocol's capacity a quorum made adds back.
  , aebMinScale :: !Double
  -- ^ The capacity never shrinks below this share of what the protocol allows.
  }
  deriving (Eq, Show)

defaultLeiosAdaptiveEbConfig :: LeiosAdaptiveEbConfig
defaultLeiosAdaptiveEbConfig =
  MkLeiosAdaptiveEbConfig
    { aebDecrease = 0.8
    , aebIncrease = 0.02
    , aebMinScale = 0.1
    }

-- | Take whether an announcement whose certification was possible missed its
-- quorum, and move the share of the protocol's endorser-block capacity to
-- forge with.
stepAdaptiveEb :: LeiosAdaptiveEbConfig -> Bool -> Double -> Double
stepAdaptiveEb cfg missed scale
  | missed = max (aebMinScale cfg) (scale * aebDecrease cfg)
  | otherwise = min 1 (scale + aebIncrease cfg)

-- | One sample of the controller, at the block after one that announced.
data TraceLeiosAdaptiveEb = TraceLeiosAdaptiveEb
  { aebPoint :: !LeiosPoint
  -- ^ The announced endorser block.
  , aebCertifiable :: !Bool
  -- ^ Whether the next block came late enough to certify it.
  , aebQuorumReached :: !Bool
  , aebCapacityScale :: !Double
  -- ^ The share of the protocol's endorser-block capacity to forge with now.
  }
  deriving (Eq, Show)

-- | Follow the selection, and on each block that extends one which announced
-- an endorser block, take whether that announcement collected its quorum and
-- move the capacity scale in the given variable.
--
-- Samples only while the node is caught up: a node syncing past old
-- announcements has none of their votes.
runAdaptiveEndorsements ::
  forall m blk.
  ( IOLike m
  , ConvertRawHash blk
  , LedgerSupportsProtocol blk
  ) =>
  Tracer m TraceLeiosAdaptiveEb ->
  LeiosAdaptiveEbConfig ->
  TopLevelConfig blk ->
  ChainDB m blk ->
  VoteState m blk ->
  -- | Whether the node is caught up.
  STM m Bool ->
  StrictTVar m Rational ->
  m Void
runAdaptiveEndorsements tracer aebCfg cfg chainDB voteState caughtUp scaleVar =
  go Nothing 1
 where
  go :: Maybe (HeaderHash blk, ExtLedgerState blk EmptyMK) -> Double -> m Void
  go lastTip scale = do
    (hash, slot, prevHash, ext, isCaughtUp) <- atomically $ do
      chain <- ChainDB.getCurrentChain chainDB
      ext <- ChainDB.getCurrentLedger chainDB
      case (newHead chain, headerStateTip (headerState ext)) of
        -- The selection and its ledger state agree on the tip, and it moved.
        (Just hdr, NotOrigin tip)
          | annTipHash tip == headerHash hdr
          , Just (annTipHash tip) /= (fst <$> lastTip) -> do
              isCaughtUp <- caughtUp
              pure (annTipHash tip, annTipSlotNo tip, headerPrevHash hdr, ext, isCaughtUp)
        _ -> retry
    scale' <- case lastTip of
      Just (prev, prevExt)
        | prevHash == BlockHash prev
        , isCaughtUp ->
            sample prev prevExt slot scale
      _ -> pure scale
    go (Just (hash, ext)) scale'

  newHead :: AnchoredFragment (Header blk) -> Maybe (Header blk)
  newHead = either (const Nothing) Just . AF.head

  -- The block at this slot extends the announcing one, whose state is given.
  sample announcer announcerExt slot scale =
    case getCertifiableLeiosAnnouncement (Proxy @(BlockProtocol blk)) chainDep of
      Nothing -> pure scale
      Just announcement -> do
        reached <-
          fmap isJust . atomically $
            getCertificate voteState (toRankingBlockHash (Proxy @blk) announcer)
        let scale'
              | reached = stepAdaptiveEb aebCfg False scale
              | certifiable = stepAdaptiveEb aebCfg True scale
              | otherwise = scale
        atomically $ writeTVar scaleVar (toRational scale')
        traceWith tracer $
          TraceLeiosAdaptiveEb
            { aebPoint = MkLeiosPoint announcerSlot (announcementEbHash announcement)
            , aebCertifiable = certifiable
            , aebQuorumReached = reached
            , aebCapacityScale = scale'
            }
        pure scale'
   where
    chainDep = headerStateChainDep (headerState announcerExt)

    announcerSlot :: SlotNo
    announcerSlot = case headerStateTip (headerState announcerExt) of
      NotOrigin tip -> annTipSlotNo tip
      Origin -> 0

    -- As header validation decides it: on the announcing block's state ticked
    -- to the next block's slot.
    certifiable =
      either (const False) id . runExcept $ do
        ledgerView <-
          forecastFor (ledgerViewForecastAt (configLedger cfg) (ledgerState announcerExt)) slot
        let ticked = tickChainDepState (configConsensus cfg) ledgerView slot chainDep
        pure $ isRight $ leiosAnnouncementToCertify (configConsensus cfg) slot ticked
