{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests that the node writes each endorser block that it forges to the
-- LeiosDB, and acquires and relays it as it would one fetched from a peer,
-- that a prepared block contains a Leios certificate exactly when it may,
-- that 'prepareBlock' fills the block before the endorser block, that a slow
-- tick costs no slot that the node had time for, and that the node checks each
-- slot once, updating the forge state.
module Test.Consensus.Leios.Forge (tests) where

import Cardano.Crypto.DSIGN.Class (genKeyDSIGN)
import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Crypto.Seed (mkSeedFromBytes)
import Cardano.Ledger.BaseTypes (UnitInterval, boundRational)
import Control.Monad (when)
import Control.Monad.Class.MonadTimer.SI (threadDelay)
import Control.Monad.IOSim (IOSim, runSimOrThrow)
import Control.Tracer (Tracer (..), emit, nullTracer)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (for_, toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust, isJust)
import Data.Word (Word64)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime (RelativeTime, SystemTime (..))
import Ouroboros.Consensus.BlockchainTime.API (waitForSlot)
import Ouroboros.Consensus.Ledger.Abstract (GetTip (..))
import Ouroboros.Consensus.Ledger.SupportsMempool (HasTxId (..), LedgerSupportsMempool (..))
import Ouroboros.Consensus.Leios.Acquisitions
  ( LeiosAcquisition (..)
  , LeiosAcquisitions (..)
  )
import Ouroboros.Consensus.Leios.NotifyLog (Notification (..), nextNotifyLog, notifyLogStart)
import Ouroboros.Consensus.Leios.Protocol
  ( LeiosAnnouncement (..)
  , LeiosProtocol (..)
  , NotCertifiable (..)
  , WhyNotCertifiable (..)
  )
import Ouroboros.Consensus.Leios.Types
import Ouroboros.Consensus.Mempool (addTxs)
import Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
  ( AnnouncingHeader (..)
  )
import Ouroboros.Consensus.Node.Tracers
  ( TraceForgeEvent (..)
  , TraceLabelCreds (..)
  , Tracers' (..)
  , nullTracers
  )
import Ouroboros.Consensus.NodeKernel (NodeKernel (..))
import Ouroboros.Consensus.NodeKernel.Forge (forge, prepareBlock)
import Ouroboros.Consensus.Storage.ChainDB.API (getCurrentChain)
import Ouroboros.Consensus.Storage.LeiosDB.API
  ( LeiosDbReader (..)
  , LeiosDbWriter (..)
  , Promise (..)
  , withReader
  , withWriter
  )
import Ouroboros.Consensus.Util.EarlyExit (withEarlyExit_)
import Ouroboros.Consensus.Util.IOLike
  ( DiffTime
  , StrictTVar
  , atomically
  , modifyTVar
  , newTQueueIO
  , newTVarIO
  , orElse
  , readTQueue
  , readTVar
  , readTVarIO
  , uncheckedNewTVarM
  , writeTQueue
  , writeTVar
  )
import qualified Ouroboros.Network.AnchoredFragment as AF
import Test.Consensus.Leios.Committee (certOf)
import Test.Consensus.Leios.NodeUnderTest
import Test.Consensus.Leios.TestBlock
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import Test.Util.TestBlock (TestHash (..))

tests :: TestTree
tests =
  testGroup
    "Forging"
    [ testCase
        "the node stores, acquires and relays each endorser block that it forges, at the point that the header announces"
        unit_storesForgedEbs
    , testProperty
        "the block contains a Leios certificate exactly when its predecessor announces and the node has a certificate and the endorser block"
        prop_certifiesExactlyWhenAllowed
    , testCase
        "preparing fills the block, and the endorser block with the transactions after the block's"
        unit_preparingFillsBlockThenEb
    , testCase
        "preparing scales endorser-block capacity and preserves ranking-block capacity"
        unit_preparingScalesEb
    , testCase
        "replacing forging credentials reloads the capacity factor"
        unit_preparingReloadsScale
    , testProperty
        "despite a slow tick, the node forges in each slot it leads that it has time for, and prepares when it can"
        prop_slowTick
    , testCase
        "the node checks each slot it does not lead once, in order and at most the lead time early, updating the forge state"
        unit_checksSlotsNotLed
    ]

-- | The node leads every slot and forges with 'certForging' for slots 0 to
-- 'lastSlot', preparing each block from the slot before. Preparing the block of
-- one slot takes long, as ticking across an epoch boundary may.
--
-- * If the node gives up a slot it leads, although it was not busy forging an
--   earlier block for all of that slot, the first check fails. For example,
--   one that drops a block whose preparing runs past the slot's onset.
-- * If the node forges a block before its slot, the second check fails.
-- * If the node forges a block it began preparing without what it prepared,
--   the third check fails.
-- * If the node does not prepare a block, although it was done with the block
--   before ahead of its slot, the fourth check fails.
-- * If the node does not check each slot it forges in once, at most the lead
--   time early, the fifth check fails.
-- * If the node does not update the forge state for each slot it forges in, in
--   order, the sixth check fails.
prop_slowTick :: SlowTick -> Property
prop_slowTick slowTick@SlowTick{tickTime} =
  cover 15 (tickTime < 1) "preparing ends before the slot" $
    cover 15 (1 <= tickTime && tickTime < 2) "preparing ends in the slot" $
      cover 15 (2 <= tickTime && tickTime < 3) "preparing ends in the next slot" $
        cover 10 (3 <= tickTime) "preparing spans a whole slot" $
          conjoin
            [ counterexample "a slot the node leads and has time for has no block" $
                [slot | slot <- [0 .. lastSlot], slot `notElem` chainSlots, not (busyFor slot)] === []
            , counterexample "a block is forged before its slot" $
                [slot | (slot, time) <- forgedAt, time < slotOnset slot] === []
            , counterexample "a block that preparing began is forged without what it prepared" $
                [slot | (slot, _) <- preparingAt, slot <= lastSlot, slot `notElem` preparedSlots] === []
            , counterexample "a block is not prepared, although the node was ready before its slot" $
                [ slot
                | (slot, ready) <- zip (map fst forgedAt) (slotOnset 0 : map snd forgedAt)
                , ready < slotOnset slot
                , slot `notElem` map fst preparingAt
                ]
                  === []
            , counterexample "the node does not check each slot it forges in once, at most the lead time early" $
                conjoin
                  [ [ check
                    | (_, event) <- events
                    , let check = checkOf event
                    , Just slot <- [checkedSlot check]
                    , slot <= lastSlot
                    ]
                      === concat [[Started slot, Led slot] | (slot, _) <- forgedAt]
                  , [ slot
                    | (time, TraceStartLeadershipCheck slot _) <- events
                    , slot > 0
                    , time < slotOnset (pred slot)
                    ]
                      === []
                  ]
            , counterexample "the node does not update the forge state for each slot it forges in, in order" $
                map NE.head (NE.group [slot | (slot, _) <- forgeStateUpdates, slot <= lastSlot])
                  === map fst forgedAt
            ]
 where
  Forging{chainSlots, forgeEvents = events, forgeStateUpdates} =
    runSimOrThrow $ forgingUpTo certForging (Just slowTick)

  forgedAt = [(slot, time) | (time, TraceForgedBlock slot _ _ _ _) <- events]
  preparingAt = [(slot, time) | (time, TraceStartPreparing slot _) <- events]
  preparedSlots = [slot | (_, TraceStartForgePrepared slot) <- events]

  -- Whether the node was busy with an earlier block, from preparing it until
  -- forging it, for all of the slot.
  busyFor slot =
    or
      [ preparing <= slotOnset slot && slotOnset (succ slot) <= forged
      | (earlier, preparing) <- preparingAt
      , earlier < slot
      , (forgedSlot, forged) <- forgedAt
      , forgedSlot == earlier
      ]

-- | Which slot's block takes long to prepare, and how long.
data SlowTick = SlowTick
  { slowSlot :: SlotNo
  , tickTime :: DiffTime
  }
  deriving Show

instance Arbitrary SlowTick where
  -- Half a millisecond off whole seconds, preparing never ends right at a
  -- slot's onset, where the forge and the clock may go in either order.
  arbitrary =
    SlowTick
      <$> (SlotNo <$> choose (1, 4))
      <*> ((\ms -> (fromInteger ms + 0.5) / 1000) <$> choose (0, 3499))

-- | A node that leads no slot runs up to 'lastSlot', with a lead time of one
-- slot, so it checks each slot once the slot is within the lead time.
--
-- * If the node does not update the forge state once for each slot, in order,
--   the first check fails. That is what evolves the KES key in time.
-- * If the node checks a slot more than the lead time early, the second check
--   fails.
-- * If the node traces anything for a slot but the start and the outcome of its
--   check, which tooling counts per slot, the third check fails.
unit_checksSlotsNotLed :: Assertion
unit_checksSlotsNotLed = do
  map fst forgeStateUpdates @?= slots
  [slot | (slot, time) <- forgeStateUpdates, slot > 0, time < slotOnset (pred slot)] @?= []
  [checkOf event | (_, event) <- forgeEvents] @?= concat [[Started slot, NotLed slot] | slot <- slots]
 where
  Forging{forgeEvents, forgeStateUpdates} = runSimOrThrow $ forgingUpTo notLeading Nothing

  -- The last one is within the lead time when the run ends.
  slots = [0 .. succ lastSlot]

-- | A forging that leads no slot: the test protocol lets only a node without
-- keys lead.
notLeading :: BlockForging (IOSim s) LeiosTestBlock
notLeading =
  certForging
    { forgeLabel = "notLeading"
    , canBeLeader = [genKeyDSIGN (mkSeedFromBytes (BS.replicate 32 42))]
    }

-- | A leadership check, as a forge event shows it, or another forge event.
data Check = Started SlotNo | Led SlotNo | NotLed SlotNo | Other String
  deriving (Eq, Show)

checkOf :: TraceForgeEvent Blk -> Check
checkOf = \case
  TraceStartLeadershipCheck slot _ -> Started slot
  TraceNodeIsLeader slot -> Led slot
  TraceNodeNotLeader slot -> NotLed slot
  event -> Other (takeWhile (/= ' ') (show event))

-- | The slot of a leadership check.
checkedSlot :: Check -> Maybe SlotNo
checkedSlot = \case
  Started slot -> Just slot
  Led slot -> Just slot
  NotLed slot -> Just slot
  Other _ -> Nothing

-- | The last slot whose block 'prop_slowTick' checks.
lastSlot :: SlotNo
lastSlot = 7

-- | What the node did, forging up to 'lastSlot'.
data Forging = Forging
  { chainSlots :: [SlotNo]
  -- ^ The slots of the blocks on the chain.
  , forgeEvents :: [(RelativeTime, TraceForgeEvent Blk)]
  -- ^ Each forge event, with when the node traced it.
  , forgeStateUpdates :: [(SlotNo, RelativeTime)]
  -- ^ The slot of each update of the forge state, with when the node made it.
  }

-- | The node forges up to 'lastSlot' with this forging, and the slow tick if
-- any.
forgingUpTo :: BlockForging (IOSim s) LeiosTestBlock -> Maybe SlowTick -> IOSim s Forging
forgingUpTo blockForging slowTick = do
  events <- uncheckedNewTVarM []
  updates <- uncheckedNewTVarM []
  withNodeTracers nullTracers{forgeTracer = slowTickTracer events} $ \node -> do
    setBlockForging (nodeKernel node) [MkBlockForging (pure (recordingUpdates updates))]
    -- A slot is one second. The half slot lets the forge of the last slot add
    -- its block to the ChainDB.
    threadDelay (fromIntegral (unSlotNo lastSlot) + 0.5)
    chain <- atomically $ getCurrentChain (nodeChainDB node)
    Forging (map blockSlot (AF.toOldestFirst chain))
      <$> (reverse <$> readTVarIO events)
      <*> (reverse <$> readTVarIO updates)
 where
  -- Preparing traces 'TraceStartPreparing' right before it ticks.
  slowTickTracer events = Tracer . emit $ \(TraceLabelCreds _ event) -> do
    now <- systemTimeCurrent nodeSystemTime
    atomically $ modifyTVar events ((now, event) :)
    case (slowTick, event) of
      (Just SlowTick{slowSlot, tickTime}, TraceStartPreparing slot _)
        | slot == slowSlot -> threadDelay tickTime
      _ -> pure ()

  recordingUpdates updates =
    blockForging
      { updateForgeState = \cfg slot tickedChainDepState -> do
          now <- systemTimeCurrent nodeSystemTime
          atomically $ modifyTVar updates ((slot, now) :)
          updateForgeState blockForging cfg slot tickedChainDepState
      }

-- | The node prepares a block for slot 1 from the start of slot 0, with more
-- transactions in its mempool than the block holds.
--
-- * If preparing does not fill the block first, the first check fails.
-- * If preparing does not fill the endorser block with the transactions after
--   the block's, the second check fails.
unit_preparingFillsBlockThenEb :: Assertion
unit_preparingFillsBlockThenEb = do
  let (blockTxs, ebTxs) = runSimOrThrow (preparedFromFullMempool maxBound)
  blockTxs @?= map LeiosTestTxId [1 .. 100]
  ebTxs @?= map LeiosTestTxId [101 .. 180]

unit_preparingScalesEb :: Assertion
unit_preparingScalesEb =
  for_ [(0, 0), (1 / 10, 10), (1 / 2, 50), (1, 80)] $ \(factor, count) -> do
    let (blockTxs, ebTxs) =
          runSimOrThrow (preparedFromFullMempool (fromJust (boundRational factor)))
    blockTxs @?= map LeiosTestTxId [1 .. 100]
    ebTxs @?= map LeiosTestTxId [101 .. 100 + count]

unit_preparingReloadsScale :: Assertion
unit_preparingReloadsScale = do
  let selected = runSimOrThrow $ withNode $ \node -> do
        snapshots <- newTQueueIO
        let kernel = nodeKernel node
            install factor =
              setBlockForging
                kernel
                [ MkBlockForging . pure $
                    certForging
                      { forgeEbCapacityScale = factor
                      , forgeBlock = \args@ForgeBlockArgs{fbCurrentSlotNo, fbTxs, fbEbTxs} -> do
                          atomically $ writeTQueue snapshots (fbCurrentSlotNo, (length fbTxs, length fbEbTxs))
                          forgeBlock certForging args
                      }
                ]
            nextAfter previous = do
              (slot, counts) <- atomically $ readTQueue snapshots
              if slot > previous then pure (slot, counts) else nextAfter previous
        -- The recording forge emits empty blocks, leaving the same transactions
        -- available after each replacement of the forging records.
        _ <- addTxs (getMempool kernel) [LeiosTestGenTx n | n <- [1 .. 180]]
        install maxBound
        (fullSlot, full) <- nextAfter 0
        install minBound
        (disabledSlot, disabled) <- nextAfter fullSlot
        install (fromJust (boundRational (1 / 2)))
        (_, reduced) <- nextAfter disabledSlot
        pure [full, disabled, reduced]
  selected @?= [(100, 80), (100, 0), (100, 50)]

-- | The transactions of the block and of the endorser block that 'forge' forges
-- in slot 1 with what 'prepareBlock' prepared.
preparedFromFullMempool ::
  UnitInterval -> IOSim s ([TxId (GenTx Blk)], [TxId (GenTx Blk)])
preparedFromFullMempool capacityScale = withNode $ \node ->
  preparedOn node capacityScale 1 [1 .. 180]

preparedOn ::
  NodeUnderTest (IOSim s) ->
  UnitInterval ->
  SlotNo ->
  [Word64] ->
  IOSim s ([TxId (GenTx Blk)], [TxId (GenTx Blk)])
preparedOn node capacityScale slot txIds = do
  let kernel = nodeKernel node
      mempool = getMempool kernel
      cfg = nodeTopLevelConfig node
  _ <- addTxs mempool [LeiosTestGenTx n | n <- txIds]
  forged <- uncheckedNewTVarM Nothing
  let blockForging = (txsForging forged){forgeEbCapacityScale = capacityScale}
  prepared <-
    prepareBlock
      nullTracer
      cfg
      nodeSystemTime
      (nodeChainDB node)
      (getLeiosDB kernel)
      mempool
      blockForging
      (const $ pure Nothing)
      slot
      (slotOnset slot)
  _ <- atomically $ waitForSlot (getBlockchainTime kernel) slot
  withEarlyExit_ $
    forge
      nullTracer
      nullTracer
      cfg
      (nodeChainDB node)
      mempool
      blockForging
      (\_ _ _ -> pure ())
      slot
      ()
      prepared
  readTVarIO forged >>= maybe (error "forge forged no block") pure

-- | A forging that leads in every slot, and records the transactions of the
-- block and of the endorser block it forges. It announces no endorser block.
txsForging ::
  StrictTVar (IOSim s) (Maybe ([TxId (GenTx Blk)], [TxId (GenTx Blk)])) ->
  BlockForging (IOSim s) LeiosTestBlock
txsForging forged =
  certForging
    { forgeLabel = "txsForging"
    , forgeBlock = \args@ForgeBlockArgs{fbTxs, fbEbTxs} -> do
        atomically $ writeTVar forged $ Just (map idOf fbTxs, map idOf fbEbTxs)
        forgeBlock certForging args
    }
 where
  idOf = txId . txForgetValidated

-- | 'prepareBlock' and 'forge' run for the slot after the tip of a generated
-- chain, with a certificate callback that gives a certificate or not, and
-- with the closures of the announced endorser blocks in the LeiosDB or not.
--
-- * If preparing asks for a certificate when the predecessor announces nothing,
--   or for that of another block than the predecessor, the first check fails.
--   For example, a forger that takes the latest announcement on the chain
--   fails it when only an older block announces.
-- * If the block does not contain the certificate that the callback gives, or
--   contains one that the callback did not give, the second check fails.
-- * If the traces do not say what preparing decided, the third, the fourth or
--   the fifth check fails.
prop_certifiesExactlyWhenAllowed :: Scenario -> Property
prop_certifiesExactlyWhenAllowed scenario@Scenario{nodeHasCert, nodeHasEb} =
  checkCoverage
    . cover 8 (predecessorAnnounces && nodeHasCert && nodeHasEb) "the block certifies"
    . cover 15 (predecessorAnnounces && not nodeHasCert) "the node has no certificate"
    . cover 8 (predecessorAnnounces && nodeHasCert && not nodeHasEb) "the node has no endorser block"
    . cover 10 onlyAnOlderBlockAnnounces "only an older block announces"
    . cover 5 (null chain) "the predecessor is genesis"
    $ conjoin
      [ counterexample "preparing asks for the wrong certificates" $
          certRequests outcome === [realPointToPoint point | Just (point, _) <- [predecessorAnnouncement]]
      , counterexample "the block contains the wrong certificate" $
          certInBlock outcome === expectedCert
      , counterexample "the traces show the wrong certifying block" $
          certifyingBlockTraces outcome
            === [ (realPointToPoint point, announcementEbHash announcement)
                | Just (point, announcement) <- [predecessorAnnouncement]
                , nodeHasCert
                , nodeHasEb
                ]
      , counterexample "the traces show the wrong reason for not certifying" $
          notCertifiableTraces outcome
            === [NoCertifiableAnnouncement NothingAnnounced | not predecessorAnnounces]
      , counterexample "the traces show the wrong endorser block missing" $
          noEndorserBlockTraces outcome
            === [ MkLeiosPoint (realPointSlot point) (announcementEbHash announcement)
                | Just (point, announcement) <- [predecessorAnnouncement]
                , nodeHasCert
                , not nodeHasEb
                ]
      ]
 where
  chain = chainOf scenario
  outcome = runSimOrThrow $ forgeOnTopOf chain nodeHasEb (certificateCallback nodeHasCert)

  -- The point and the announcement of the block that the forged block
  -- extends, if that block announces.
  predecessorAnnouncement = case reverse chain of
    [] -> Nothing
    predecessor : _ ->
      (\announcement -> (blockRealPoint predecessor, announcement))
        <$> getLeiosAnnouncement (Proxy @LeiosTestProtocol) (getHeader predecessor)

  predecessorAnnounces = isJust predecessorAnnouncement

  onlyAnOlderBlockAnnounces = not predecessorAnnounces && or (announces scenario)

  expectedCert
    | nodeHasCert && nodeHasEb = certificateFor . fst <$> predecessorAnnouncement
    | otherwise = Nothing

-- | The chain that the node holds, whether the node has a certificate, and
-- whether it holds the closures of the announced endorser blocks.
data Scenario = Scenario
  { announces :: [Bool]
  -- ^ For each block of the chain, oldest first, whether it announces an
  -- endorser block.
  , nodeHasCert :: Bool
  -- ^ Whether the certificate callback gives a certificate.
  , nodeHasEb :: Bool
  -- ^ Whether the LeiosDB holds the closure of each announced endorser block.
  }
  deriving Show

instance Arbitrary Scenario where
  arbitrary = do
    chainLength <- choose (0, 6)
    Scenario <$> vectorOf chainLength arbitrary <*> arbitrary <*> arbitrary
  shrink Scenario{announces, nodeHasCert, nodeHasEb} =
    [ Scenario announces' nodeHasCert' nodeHasEb'
    | (announces', nodeHasCert', nodeHasEb') <- shrink (announces, nodeHasCert, nodeHasEb)
    ]

-- | The chain of the scenario. Its first block is in slot 1, and each next
-- block is in the next slot.
chainOf :: Scenario -> [Blk]
chainOf Scenario{announces} =
  zipWith announceIf announces (iterate successorLeiosBlock (firstLeiosBlock 1))
 where
  announceIf False blk = blk
  announceIf True blk =
    setAnnouncement (endorserBlockHash eb) (encodeEndorserBlockSize eb) blk
   where
    eb = forgedEbBody (scenarioEb blk)

-- | The endorser block that the block announces in a scenario, if it does.
scenarioEb :: Blk -> ForgedEndorserBlock
scenarioEb blk = forgeLeiosEb minBound (txInSlot (blockSlot blk) :| [])

-- | The callback gives the certificate of the announcing block, if the node has
-- certificates at all.
certificateCallback :: Bool -> Point Blk -> IOSim s (Maybe LeiosCert)
certificateCallback nodeHasCert point
  | nodeHasCert = pure $ certificateFor <$> withOriginToMaybe (pointToWithOriginRealPoint point)
  | otherwise = pure Nothing

-- | A certificate that the whole test committee makes for the block at this
-- point.
certificateFor :: RealPoint Blk -> LeiosCert
certificateFor point =
  certOf (toRankingBlockHash (Proxy @Blk) (realPointHash point)) [0, 1, 2]

-- | What preparing and forging did.
data CertOutcome = CertOutcome
  { certRequests :: [Point Blk]
  -- ^ The argument of each call of the certificate callback, oldest first.
  , certInBlock :: Maybe LeiosCert
  -- ^ The certificate in the forged block.
  , certifyingBlockTraces :: [(Point Blk, EndorserBlockHash)]
  -- ^ The announcing block and the certified endorser block of each
  -- 'TraceForgedBlock' of a block that certifies.
  , notCertifiableTraces :: [NotCertifiable]
  -- ^ The reason of each 'TraceNotCertifiable'.
  , noEndorserBlockTraces :: [LeiosPoint]
  -- ^ The endorser block of each 'TraceNoEndorserBlock'.
  }

-- | Add the chain to the node, and the closures of the endorser blocks it
-- announces to the LeiosDB if so told, then prepare a block with
-- 'certForging' for the slot after the chain's tip, and forge it in that slot.
forgeOnTopOf ::
  [Blk] ->
  Bool ->
  (Point Blk -> IOSim s (Maybe LeiosCert)) ->
  IOSim s CertOutcome
forgeOnTopOf chain holdsEbs callback = withNode $ \node -> do
  addBlocks node chain
  when holdsEbs $
    withWriter (getLeiosDB (nodeKernel node)) $ \writer ->
      for_ chain $ \blk ->
        for_ (getLeiosAnnouncement (Proxy @LeiosTestProtocol) (getHeader blk)) $ \announcement -> do
          let forged = scenarioEb blk
          await
            =<< writeEbBody
              writer
              (MkLeiosPoint (blockSlot blk) (announcementEbHash announcement))
              (forgedEbBody forged)
              mempty
              (Map.fromList (zip [0 ..] (toList (forgedEbTxs forged))))
  requests <- newTVarIO []
  events <- uncheckedNewTVarM []
  let recordEvent (TraceLabelCreds _ event) = atomically $ modifyTVar events (event :)
      recordingCallback point = do
        atomically $ modifyTVar requests (point :)
        callback point
  prepared <-
    prepareBlock
      (Tracer (emit recordEvent))
      (nodeTopLevelConfig node)
      nodeSystemTime
      (nodeChainDB node)
      (getLeiosDB (nodeKernel node))
      (getMempool (nodeKernel node))
      certForging
      recordingCallback
      slotAfterTip
      (slotOnset slotAfterTip)
  _ <- atomically $ waitForSlot (getBlockchainTime (nodeKernel node)) slotAfterTip
  withEarlyExit_ $
    forge
      (Tracer (emit recordEvent))
      nullTracer
      (nodeTopLevelConfig node)
      (nodeChainDB node)
      (getMempool (nodeKernel node))
      certForging
      (\_ _ _ -> pure ())
      slotAfterTip
      ()
      prepared
  forgeEvents <- reverse <$> readTVarIO events
  certRequests <- reverse <$> readTVarIO requests
  pure
    CertOutcome
      { certRequests
      , certInBlock =
          case [blk | TraceForgedBlock _ _ blk _ _ <- forgeEvents] of
            [blk] -> blockLeiosCert blk
            blks -> error $ "forge forged " <> show (length blks) <> " blocks"
      , certifyingBlockTraces =
          [(point, ebHash) | TraceForgedBlock _ point _ _ (Just ebHash) <- forgeEvents]
      , notCertifiableTraces =
          [reason | TraceNotCertifiable _ reason <- forgeEvents]
      , noEndorserBlockTraces =
          [point | TraceNoEndorserBlock point <- forgeEvents]
      }
 where
  slotAfterTip = case reverse chain of
    [] -> 1
    tip : _ -> succ (blockSlot tip)

-- | A forging that leads in every slot. Each block extends the ledger tip and
-- contains the certificate that 'forge' gives it, if any. It announces no
-- endorser block.
certForging :: BlockForging (IOSim s) LeiosTestBlock
certForging =
  BlockForging
    { forgeLabel = "certForging"
    , forgeEbCapacityScale = maxBound
    , canBeLeader = []
    , updateForgeState = \_ _ _ -> pure $ ForgeStateUpdated ()
    , checkCanForge = \_ _ _ _ _ -> Right ()
    , forgeBlock = \ForgeBlockArgs{fbCurrentSlotNo, fbCurrentTickedLedgerState, fbLeiosCert} -> do
        let tip = castPoint (getTip fbCurrentTickedLedgerState)
        pure
          ForgeBlockResult
            { rankingBlock =
                maybe id setLeiosCert fbLeiosCert $
                  setSlot fbCurrentSlotNo $
                    blockAfter tip
            , endorserBlock = Nothing
            }
    , finalize = pure ()
    }

-- | The node runs 'forkBlockForging' with 'ebForging' for slots 0 to 3. Then
-- the test reads the chain and the LeiosDB.
--
-- * If the node forges no block, the other checks pass with no data. The
--   first check catches this.
-- * If 'forkBlockForging' does not hand the endorser block on from 'forge', or
--   if the node writes it at a slot or a hash that differs from the
--   announcement in the header, the second check fails.
-- * If the node does not write the transaction bytes, the third check fails.
-- * If the node does not emit both acquisitions at each such point, as it would
--   for an endorser block fetched from a peer, the fourth check fails.
-- * If the node does not relay the announcement and offer both the body and the
--   closure at each such point, the fifth check fails.
unit_storesForgedEbs :: Assertion
unit_storesForgedEbs = do
  let ForgeOutcome{announcedEbs, storedPoints, acquisitions, relayed} = runSimOrThrow forgedEbs
      points = [MkLeiosPoint (announcedSlot eb) (announcedHash eb) | eb <- announcedEbs]
  assertBool "the node forged no block" (not (null announcedEbs))
  sort storedPoints @?= sort points
  map storedTxs announcedEbs @?= map (Just . forgedTxs) announcedEbs
  sort acquisitions
    @?= sort (concat [[AcquiredBody point, AcquiredClosure point] | point <- points])
  sort relayed
    @?= sort
      (concat [[RelayedAnnouncement point, RelayedBody point, RelayedClosure point] | point <- points])

-- | What the chain and the LeiosDB hold after the node forges.
data ForgeOutcome = ForgeOutcome
  { announcedEbs :: [AnnouncedEb]
  -- ^ The endorser blocks that the blocks on the chain announce, oldest first.
  , storedPoints :: [LeiosPoint]
  -- ^ The points whose closures the LeiosDB holds.
  , acquisitions :: [Acquired]
  -- ^ What the node emitted as acquired.
  , relayed :: [Relayed]
  -- ^ What the node's NotifyLog holds.
  }

-- | An acquisition, comparably.
data Acquired = AcquiredBody LeiosPoint | AcquiredClosure LeiosPoint
  deriving (Eq, Ord, Show)

-- | A notification about an endorser block, comparably.
data Relayed
  = RelayedAnnouncement LeiosPoint
  | RelayedBody LeiosPoint
  | RelayedClosure LeiosPoint
  deriving (Eq, Ord, Show)

-- | An endorser block that a block on the chain announces.
data AnnouncedEb = AnnouncedEb
  { announcedSlot :: SlotNo
  , announcedHash :: EndorserBlockHash
  , forgedTxs :: [ByteString]
  -- ^ The bytes of the transactions that 'ebForging' puts in the endorser block.
  , storedTxs :: Maybe [ByteString]
  -- ^ The bytes of the transactions that the LeiosDB holds for 'announcedHash',
  -- or 'Nothing' if it does not hold all of them.
  }

-- | The node forges in each of the first slots.
forgedEbs :: IOSim s ForgeOutcome
forgedEbs = withNode $ \node -> do
  next <- subscribeLeiosAcquisitions (nodeLeiosAcquisitions node)
  setBlockForging (nodeKernel node) [MkBlockForging (pure ebForging)]
  -- A slot is one second, so the node forges in slots 0 to 3. The half slot
  -- lets the forge of slot 3 add its block to the ChainDB.
  threadDelay 3.5
  chain <- atomically $ getCurrentChain (nodeChainDB node)
  withReader (getLeiosDB (nodeKernel node)) $ \reader -> do
    announcedEbs <-
      sequence
        [ AnnouncedEb (blockSlot hdr) ebHash [txInSlot (blockSlot hdr)]
            <$> (fmap (map leiosTxBytes) <$> lookupEbClosure reader (MkLeiosPoint (blockSlot hdr) ebHash))
        | hdr <- AF.toOldestFirst chain
        , Just (ebHash, _size) <- [lthAnnouncement hdr]
        ]
    storedPoints <- scanCompleteEbClosuresNotOlderThanSlot reader 0
    acquisitions <- drain next
    relayed <- atomically $ notifications (getLeiosNotifyLog (nodeKernel node)) notifyLogStart
    pure ForgeOutcome{announcedEbs, storedPoints, acquisitions, relayed}
 where
  drain next =
    atomically ((Just <$> next) `orElse` pure Nothing) >>= \case
      Nothing -> pure []
      Just notification -> (acquiredOf notification :) <$> drain next
  acquiredOf = \case
    AcquiredEb point _size -> AcquiredBody point
    AcquiredEbTxs point -> AcquiredClosure point
  notifications notifyLog cursor =
    ( nextNotifyLog notifyLog cursor >>= \(n, cursor') ->
        (relayedOf n ++) <$> notifications notifyLog cursor'
    )
      `orElse` pure []
  relayedOf = \case
    NotifyAnnouncement anc ->
      [ RelayedAnnouncement $
          MkLeiosPoint
            (electionSlot (ancElectionId anc))
            (announcementEbHash (ancAnnouncement anc))
      ]
    NotifyBlockOffer point _size -> [RelayedBody point]
    NotifyBlockTxsOffer point -> [RelayedClosure point]
    -- The node votes for nothing here.
    NotifyVote _ -> []

-- | A forging that leads in every slot. Each block extends the ledger tip and
-- announces an endorser block with one transaction, whose bytes depend on the
-- slot, so that each endorser block has its own hash.
ebForging :: BlockForging (IOSim s) LeiosTestBlock
ebForging =
  BlockForging
    { forgeLabel = "ebForging"
    , forgeEbCapacityScale = maxBound
    , canBeLeader = []
    , updateForgeState = \_ _ _ -> pure $ ForgeStateUpdated ()
    , checkCanForge = \_ _ _ _ _ -> Right ()
    , forgeBlock = \ForgeBlockArgs{fbCurrentSlotNo, fbCurrentTickedLedgerState} -> do
        let forgedEb = forgeLeiosEb minBound (txInSlot fbCurrentSlotNo :| [])
            eb = forgedEbBody forgedEb
            ebHash = endorserBlockHash eb
            tip = castPoint (getTip fbCurrentTickedLedgerState)
        pure
          ForgeBlockResult
            { rankingBlock =
                setAnnouncement ebHash (encodeEndorserBlockSize eb) $
                  setSlot fbCurrentSlotNo $
                    blockAfter tip
            , endorserBlock = Just forgedEb
            }
    , finalize = pure ()
    }

-- | A block whose predecessor is the given point. 'forgeBlock' sets its slot.
blockAfter :: Point LeiosTestBlock -> LeiosTestBlock
blockAfter = \case
  GenesisPoint -> firstLeiosBlock 0
  BlockPoint _ (TestHash path) ->
    successorLeiosBlock $
      headerOnly (ltbHeader (firstLeiosBlock 0)){lthHash = TestHash path}

txInSlot :: SlotNo -> ByteString
txInSlot slot = BS8.pack ("tx in slot " <> show (unSlotNo slot))
