{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests that the node writes each endorser block that it forges to the
-- LeiosDB, and acquires and relays it as it would one fetched from a peer,
-- that a prepared block contains a Leios certificate exactly when it may, and
-- that 'prepareBlock' fills the block before the endorser block.
module Test.Consensus.Leios.Forge (tests) where

import Cardano.Crypto.Leios (LeiosCert)
import Control.Monad (when)
import Control.Monad.Class.MonadTimer.SI (threadDelay)
import Control.Monad.IOSim (IOSim, runSimOrThrow)
import Control.Tracer (Tracer (..), emit, nullTracer)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (for_, toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Ouroboros.Consensus.Block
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
import Ouroboros.Consensus.Node.Tracers (TraceForgeEvent (..), TraceLabelCreds (..))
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
  ( StrictTVar
  , atomically
  , modifyTVar
  , newTVarIO
  , orElse
  , readTVarIO
  , uncheckedNewTVarM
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
    ]

-- | The node prepares a block for slot 1 from the start of slot 0, with more
-- transactions in its mempool than the block holds.
--
-- * If preparing does not fill the block first, the first check fails.
-- * If preparing does not fill the endorser block with the transactions after
--   the block's, the second check fails.
unit_preparingFillsBlockThenEb :: Assertion
unit_preparingFillsBlockThenEb = do
  let (blockTxs, ebTxs) = runSimOrThrow preparedFromFullMempool
  blockTxs @?= map LeiosTestTxId [1 .. 100]
  ebTxs @?= map LeiosTestTxId [101 .. 180]

-- | The transactions of the block and of the endorser block that 'forge' forges
-- in slot 1 with what 'prepareBlock' prepared.
preparedFromFullMempool :: IOSim s ([TxId (GenTx Blk)], [TxId (GenTx Blk)])
preparedFromFullMempool = withNode $ \node -> do
  let kernel = nodeKernel node
      mempool = getMempool kernel
      cfg = nodeTopLevelConfig node
  _ <- addTxs mempool [LeiosTestGenTx n | n <- [1 .. 180]]
  forged <- uncheckedNewTVarM Nothing
  prepared <-
    prepareBlock
      nullTracer
      cfg
      nodeSystemTime
      (nodeChainDB node)
      (getLeiosDB kernel)
      mempool
      (txsForging forged)
      (const $ pure Nothing)
      1
      (slotOnset 1)
  _ <- atomically $ waitForSlot (getBlockchainTime kernel) 1
  withEarlyExit_ $
    forge
      nullTracer
      nullTracer
      cfg
      (nodeChainDB node)
      mempool
      (txsForging forged)
      (\_ _ _ -> pure ())
      1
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
  -- ^ The reason of each 'TraceForgeNotCertifiable'.
  , noEndorserBlockTraces :: [LeiosPoint]
  -- ^ The endorser block of each 'TraceForgeNoEndorserBlock'.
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
          [reason | TraceForgeNotCertifiable _ reason <- forgeEvents]
      , noEndorserBlockTraces =
          [point | TraceForgeNoEndorserBlock point <- forgeEvents]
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
      LeiosTestBlock (ltbHeader (firstLeiosBlock 0)){lthHash = TestHash path}

txInSlot :: SlotNo -> ByteString
txInSlot slot = BS8.pack ("tx in slot " <> show (unSlotNo slot))
