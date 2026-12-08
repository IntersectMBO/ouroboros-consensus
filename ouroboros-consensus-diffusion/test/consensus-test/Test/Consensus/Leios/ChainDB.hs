{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests of how the ChainDB and the LeiosDB interact: which endorser blocks the
-- ChainDB has the LeiosDB keep, once the blocks that announce and certify them
-- are immutable, when ChainSel may select a block certifying one, and what
-- node-to-client ChainSync sends for it.
module Test.Consensus.Leios.ChainDB (tests) where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Crypto.Leios (VerificationError (..))
import Codec.Serialise (deserialise)
import Control.Concurrent.Class.MonadSTM
  ( TVar
  , atomically
  , modifyTVar
  , newTVarIO
  , readTVar
  , writeTVar
  )
import qualified Control.Concurrent.Class.MonadSTM.Strict as StrictSTM
import Control.Monad (foldM, forM_, void)
import Control.Monad.Class.MonadTimer.SI (threadDelay, timeout)
import Control.Monad.IOSim (IOSim, runSimOrThrow)
import Control.ResourceRegistry (ResourceRegistry, withRegistry)
import Control.Tracer (nullTracer)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as SBS
import Data.Function ((&))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Ouroboros.Consensus.Block
  ( ChainHash (..)
  , HeaderHash
  , Point (..)
  , Proxy (..)
  , SlotNo
  , WithOrigin (..)
  , blockHash
  , blockLeiosCert
  , blockPoint
  , blockPrevHash
  , blockSlot
  , castPoint
  , pointHash
  , pointSlot
  )
import Ouroboros.Consensus.Config (configBlock, configCodec)
import Ouroboros.Consensus.Ledger.Extended (ExtValidationError (..))
import Ouroboros.Consensus.Leios.Acquisitions
  ( LeiosAcquisition (..)
  , LeiosAcquisitions (..)
  )
import Ouroboros.Consensus.Leios.Cert (LeiosCertRejection (..), LeiosClaim (..))
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement (..))
import Ouroboros.Consensus.Leios.Types
import Ouroboros.Consensus.MiniProtocol.ChainSync.Server
  ( chainSyncBlockServerFollower
  , chainSyncBlocksServer
  )
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies (LeiosFetchClientContext (..))
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision (isFocusedPoint)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel (LeiosFetchKernel (..))
import Ouroboros.Consensus.NodeKernel (NodeKernel (..))
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Storage.ChainDB.Impl.Query (getKnownEndorserBlock)
import Ouroboros.Consensus.Storage.LeiosDB (newLeiosDBInMemory)
import Ouroboros.Consensus.Storage.LeiosDB.API
  ( LeiosDbHandle (..)
  , LeiosDbReader (..)
  , LeiosDbWriter (..)
  , Promise (..)
  , withReader
  , withWriter
  )
import Ouroboros.Consensus.Storage.LeiosDB.Impl.InMemory
  ( InMemoryLeiosDb (..)
  , emptyInMemoryLeiosDb
  , newLeiosDBInMemoryWith
  )
import Ouroboros.Consensus.Util.IOLike (readMVar)
import Ouroboros.Consensus.Util.STM (forgetFingerprint)
import qualified Ouroboros.Network.AnchoredFragment as AF
import Ouroboros.Network.Block (Tip)
import qualified Ouroboros.Network.Block as Network (ChainUpdate (..))
import Ouroboros.Network.Protocol.ChainSync.Server
  ( ChainSyncServer (..)
  , ServerStIdle (..)
  , ServerStIntersect (..)
  , ServerStNext (..)
  )
import Test.Consensus.Leios.Committee (certOf)
import Test.Consensus.Leios.NodeUnderTest
import Test.Consensus.Leios.TestBlock
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Test.Util.ChainDB (emptyNodeDBs)

tests :: TestTree
tests =
  testGroup
    "ChainDB and LeiosDB"
    [ testCase "ChainSel rejects a block whose certificate a minority made" $
        runSimOrThrow
          (whyInvalid (\node -> addBlocks node [announcingA, minorityCertifyingA]) minorityCertifyingA)
          @?= Just (ExtValidationErrorLeiosCert (LeiosCertInvalid (InsufficientWeight (1 / 4))))
    , testCase "ChainSel does not verify a certificate again for a claim it established" $
        runSimOrThrow (whyInvalid addSibling minoritySibling) @?= Nothing
    , testCase "a restart forgets a certifying block off the selection, until it arrives again" $
        runSimOrThrow (heldAcrossRestart BodyOfA) @?= (True, False, True)
    , testCase "a restart keeps a certifying block on the selection" $
        runSimOrThrow (heldAcrossRestart ClosureOfA) @?= (True, True, True)
    , testCase "the GC keeps an endorser block an immutable block certifies" $
        fst (runSimOrThrow bodiesAfterGc)
          @?= Just (serialiseEndorserBlock ebA)
    , testCase "the GC evicts an endorser block no block certifies" $
        snd (runSimOrThrow bodiesAfterGc) @?= Nothing
    , testCase "ChainSel parks a certifying block until the closure arrives" $
        runSimOrThrow tipsAroundClosure
          @?= (blockPoint announcingA, blockPoint certifyingA)
    , testCase "ChainSel selects a certifying block whose closure the LeiosDB held at start" $
        runSimOrThrow tipWithClosureBeforeStart @?= blockPoint certifyingA
    , testCase
        "after a crash, the ImmutableDB drops a block certifying an endorser block the LeiosDB lost"
        $ runSimOrThrow (afterCrash immutableChain pointA LostA) @?= (blockPoint announcingA, False)
    , testCase
        "after a crash, the ImmutableDB keeps a block certifying an endorser block the LeiosDB holds"
        $ runSimOrThrow (afterCrash immutableChain pointA KeptA)
          @?= (blockPoint (immutableChain !! 5), True)
    , testCase
        "after a crash, the ImmutableDB drops a block starting a chunk that certifies an endorser block the LeiosDB lost"
        $ runSimOrThrow (afterCrash chunkStartChain chunkStartPointA LostA)
          @?= (blockPoint chunkStartAnnouncingA, False)
    , testCase
        "after a crash, the ImmutableDB keeps a block starting a chunk that certifies an endorser block the LeiosDB holds"
        $ runSimOrThrow (afterCrash chunkStartChain chunkStartPointA KeptA)
          @?= (blockPoint (chunkStartChain !! 13), True)
    , testCase
        "after losing an endorser block's row, the LeiosDB drops the later ones and takes it again"
        $ runSimOrThrow lostRowBeforeAnother @?= (blockPoint announcingA, False, True)
    , testCase "a verified certificate has LeiosFetch fetch the endorser block it certifies" $
        runSimOrThrow certifiedIsFetched @?= ([(blockSlot announcingA, pointEbHash pointA)], True)
    , testProperty
        "the node selects a longest chain of every scenario's block tree"
        prop_nodeSelectsALongestChain
    , testProperty
        "a node-to-client client follows the node's chain, getting each CertRB with its endorser block's transactions"
        prop_followsTheNodesChain
    , testCase
        "a node-to-client client that syncs from genesis after the LeiosDB's GC gets each CertRB with its endorser block's transactions"
        $ runSimOrThrow syncAfterGc @?= (Left GenesisPoint : map Right gcChainAsSent, True, True)
    , testCase
        "a node-to-client client that intersects at the block announcing A gets the block certifying A with A's transactions"
        $ runSimOrThrow afterIntersectingAtAnnouncingA
          @?= ( Just (blockPoint announcingA)
              , [Left (blockPoint announcingA), Right certifyingA{ltbTxs = [txA]}]
              )
    ]

-- | The node's chain is 'announcingA' then 'certifyingA', and the LeiosDB has
-- A's transactions. A node-to-client client already has 'announcingA', so it
-- starts from there and never receives that block on this connection.
--
-- Returns where the client and the node's chain meet, and the next two
-- messages the client gets.
afterIntersectingAtAnnouncingA :: IOSim s (Maybe (Point LeiosTestBlock), [Message])
afterIntersectingAtAnnouncingA = do
  leiosDb <- newLeiosDBInMemory
  writeEbs leiosDb (Map.singleton pointA (ebA, [txA]))
  withNodeOver leiosDb $ \node -> do
    -- Let the slots of the chain's blocks pass, so none is from the future.
    threadDelay 20
    addBlocks node [announcingA, certifyingA]
    threadDelay 1
    withRegistry $ \registry -> do
      conn0 <- connect node registry
      (found, conn1) <- findIntersect conn0 [blockPoint announcingA]
      (first, conn2) <- requestNext conn1
      (second, conn3) <- requestNext conn2
      disconnect conn3
      pure (found, catMaybes [first, second])

{-------------------------------------------------------------------------------
  A node-to-client ChainSync client
-------------------------------------------------------------------------------}

-- | What the client gets: a rollback to a point, or a block, decoded as the
-- client would.
type Message = Either (Point LeiosTestBlock) LeiosTestBlock

type Idle s =
  ServerStIdle (Serialised LeiosTestBlock) (Point LeiosTestBlock) (Tip LeiosTestBlock) (IOSim s) ()

type Next s =
  ServerStNext (Serialised LeiosTestBlock) (Point LeiosTestBlock) (Tip LeiosTestBlock) (IOSim s) ()

-- | A node-to-client ChainSync connection to the node. As in the node, it has
-- its own follower and LeiosDB reader.
data Conn s = Conn
  { connState :: ConnState s
  , connClose :: IOSim s ()
  , connFollowed :: TVar (IOSim s) [Followed]
  -- ^ What the follower told the server, oldest first, that the client has
  -- not received yet.
  }

-- | What the ChainDB follower tells the server to send.
data Followed = Forwarded (Point LeiosTestBlock) | RolledBack (Point LeiosTestBlock)
  deriving (Eq, Show)

data ConnState s
  = -- | Ready for the client's next request.
    Idle (Idle s)
  | -- | The client is at the node's tip. The server answers once the chain
    -- changes.
    Awaiting (IOSim s (Next s))

-- | Open a connection, running the node's node-to-client ChainSync server.
connect :: NodeUnderTest (IOSim s) -> ResourceRegistry (IOSim s) -> IOSim s (Conn s)
connect node registry = do
  reader <- openReader (getLeiosDB (nodeKernel node))
  followed <- newTVarIO []
  follower <- recording followed <$> chainSyncBlockServerFollower chainDB registry
  idle <-
    runChainSyncServer $
      chainSyncBlocksServer
        nullTracer
        chainDB
        (configBlock cfg)
        (configCodec cfg)
        (getKnownEndorserBlock (Proxy @LeiosTestBlock) reader)
        follower
  pure
    Conn
      { connState = Idle idle
      , connClose = ChainDB.followerClose follower >> closeReader reader
      , connFollowed = followed
      }
 where
  chainDB = nodeChainDB node
  cfg = nodeTopLevelConfig node

  recording var f =
    f
      { ChainDB.followerInstruction =
          ChainDB.followerInstruction f >>= \mu -> mapM_ (record var) mu >> pure mu
      , ChainDB.followerInstructionBlocking =
          ChainDB.followerInstructionBlocking f >>= \u -> record var u >> pure u
      }
  record var u = atomically $ modifyTVar var (<> [followedOf u])
  followedOf = \case
    Network.AddBlock (ChainDB.WithPoint _ pt) -> Forwarded pt
    Network.RollBack pt -> RolledBack pt

-- | Take the oldest of what the follower told the server, if any.
takeFollowed :: Conn s -> IOSim s (Maybe Followed)
takeFollowed conn = atomically $ do
  followed <- readTVar (connFollowed conn)
  case followed of
    [] -> pure Nothing
    f : fs -> Just f <$ writeTVar (connFollowed conn) fs

disconnect :: Conn s -> IOSim s ()
disconnect = connClose

-- | Offer the client's chain, newest first. Where the node's chain meets it,
-- if anywhere.
findIntersect ::
  Conn s -> [Point LeiosTestBlock] -> IOSim s (Maybe (Point LeiosTestBlock), Conn s)
findIntersect conn points = case connState conn of
  Awaiting _ -> error "findIntersect: the client is waiting for the node's chain to change"
  Idle idle ->
    recvMsgFindIntersect idle points >>= \case
      SendMsgIntersectFound pt _tip next -> (,) (Just pt) . idleConn conn <$> runChainSyncServer next
      SendMsgIntersectNotFound _tip next -> (,) Nothing . idleConn conn <$> runChainSyncServer next

-- | Ask for the next message. At the node's tip, wait a second for the node's
-- chain to change, and give 'Nothing' if it doesn't.
requestNext :: Conn s -> IOSim s (Maybe Message, Conn s)
requestNext conn = case connState conn of
  Idle idle ->
    recvMsgRequestNext idle >>= \case
      Left next -> receive next
      Right awaiting -> pure (Nothing, conn{connState = Awaiting awaiting})
  Awaiting awaiting ->
    timeout 1 awaiting >>= \case
      Nothing -> pure (Nothing, conn)
      Just next -> receive next
 where
  receive = \case
    SendMsgRollBackward pt _tip next -> (,) (Just (Left pt)) . idleConn conn <$> runChainSyncServer next
    SendMsgRollForward (Serialised bytes) _tip next ->
      (,) (Just (Right (deserialise bytes))) . idleConn conn <$> runChainSyncServer next

-- | The connection, ready for the client's next request.
idleConn :: Conn s -> Idle s -> Conn s
idleConn conn idle = conn{connState = Idle idle}

{-------------------------------------------------------------------------------
  Scenarios for a node-to-client client
-------------------------------------------------------------------------------}

-- | Blocks the node adds, in order, with the client's steps in between. The
-- LeiosDB holds every endorser block a block announces, with its
-- transactions, before the node starts.
data Scenario = Scenario
  { scEbs :: Map LeiosPoint (EndorserBlock, [BS.ByteString])
  -- ^ Each endorser block, and its transactions.
  , scAnnounced :: Map (HeaderHash LeiosTestBlock) LeiosPoint
  -- ^ The endorser block each block announces, if any.
  , scSteps :: [Step]
  }

data Step
  = -- | The node adds this block, whose predecessor it already has.
    AddBlock LeiosTestBlock
  | -- | The client asks for this many messages.
    RequestNext Int
  | -- | The client reconnects, offering its chain from this many blocks back
    -- from its tip.
    Reconnect Int

instance Show Scenario where
  show Scenario{scAnnounced, scSteps} = unlines (map showStep scSteps)
   where
    -- Without the certificate, which is long and says nothing here.
    showStep = \case
      AddBlock blk ->
        unwords $
          ["AddBlock", show (blockPoint blk)]
            <> ["certifies" | isJust (blockLeiosCert blk)]
            <> ["announces" | Map.member (blockHash blk) scAnnounced]
      RequestNext n -> "RequestNext " <> show n
      Reconnect n -> "Reconnect " <> show n

-- | A tree of up to 10 blocks with forks, added parents first, with the
-- client's steps after each block.
genScenario :: Gen Scenario
genScenario = do
  n <- choose (1, 10)
  (blocks, scEbs, scAnnounced) <- genBlockTree n
  scSteps <- concat <$> mapM (\blk -> (AddBlock blk :) <$> genClientSteps) blocks
  pure Scenario{scEbs, scAnnounced, scSteps}
 where
  genClientSteps = do
    requests <- frequency [(2, pure []), (3, (: []) . RequestNext <$> choose (1, 3))]
    reconnects <- frequency [(5, pure []), (1, (: []) . Reconnect <$> choose (0, 4))]
    pure (requests <> reconnects)

-- | A tree of this many blocks, parents first, the endorser blocks they
-- announce, and which block announces which.
--
-- A block's parent is usually one of the three newest blocks, so the tree has
-- short forks. A block whose parent announces an endorser block usually
-- certifies it. Any block may announce one, with one to three transactions.
genBlockTree ::
  Int ->
  Gen
    ( [LeiosTestBlock]
    , Map LeiosPoint (EndorserBlock, [BS.ByteString])
    , Map (HeaderHash LeiosTestBlock) LeiosPoint
    )
genBlockTree = go [] Map.empty Map.empty Map.empty 0 0
 where
  -- added: the blocks so far, newest first
  -- ebs: the announced endorser blocks
  -- announced: the endorser block each block announces
  -- children: how many children each block has, so siblings get different hashes
  -- roots: how many blocks start at genesis, so each gets a different hash
  -- key: the next unused number, for endorser block hashes and transactions
  go added ebs announced _ _ _ 0 = pure (reverse added, ebs, announced)
  go added ebs announced children roots key n = do
    parent <-
      frequency $
        (1, pure Nothing)
          : [(4, Just <$> elements (take 3 added)) | not (null added)]
            <> [(2, Just <$> elements added) | not (null added)]
    let base = case parent of
          Nothing -> firstLeiosBlock (roots + 1)
          Just p ->
            iterate forkLeiosBlock (successorLeiosBlock p)
              !! Map.findWithDefault 0 (blockHash p) children
        children' = maybe id (\p -> Map.insertWith (+) (blockHash p) 1) parent children
        roots' = maybe (roots + 1) (const roots) parent
    certifies <- case parent of
      Just p | Map.member (blockHash p) announced -> frequency [(3, pure True), (1, pure False)]
      _ -> pure False
    let withCert = case parent of
          Just p | certifies -> setLeiosCert (certOf (rbHashOf p) [0, 1, 2]) base
          _ -> base
    announces <- arbitrary
    nTxs <- choose (1, 3)
    let txs = [SBS.fromShort (numbered (key + i)) | i <- [1 .. nTxs]]
        eb = endorserBlockFromTxBytes (NE.fromList txs)
        point = MkLeiosPoint (blockSlot base) (UnsafeHash (numbered key))
        blk
          | announces = setAnnouncement (pointEbHash point) (encodeEndorserBlockSize eb) withCert
          | otherwise = withCert
        (ebs', announced')
          | announces = (Map.insert point (eb, txs) ebs, Map.insert (blockHash blk) point announced)
          | otherwise = (ebs, announced)
    go (blk : added) ebs' announced' children' roots' (key + nTxs + 1) (n - 1)

-- | 32 bytes, different for each number.
numbered :: Int -> SBS.ShortByteString
numbered i = SBS.pack (replicate 24 0 <> [fromIntegral (i `shiftR` s) | s <- [56, 48 .. 0]])

-- | Write each endorser block of the scenario, with its transactions.
writeEbs :: LeiosDbHandle (IOSim s) -> Map LeiosPoint (EndorserBlock, [BS.ByteString]) -> IOSim s ()
writeEbs leiosDb ebs = withWriter leiosDb $ \writer ->
  forM_ (Map.toList ebs) $ \(point, (eb, txs)) -> do
    void $ await =<< writeEbBody writer point eb mempty mempty
    void $ await =<< writeTxs writer point (Map.fromList (zip [0 ..] txs))

-- | The node accepts every block of a scenario: it selects a chain as long as
-- the tree's longest. Up to 10 blocks, as k is 10, so the node can switch to
-- any fork.
prop_nodeSelectsALongestChain :: Property
prop_nodeSelectsALongestChain =
  forAll genScenario $ \scenario ->
    runSimOrThrow (tipAfter scenario)
      === NotOrigin (maximum (map blockSlot (Map.elems (scenarioBlocks scenario))))
 where
  tipAfter scenario = withScenarioNode scenario $ \node -> do
    forM_ (scSteps scenario) $ \case
      AddBlock blk -> addBlock node scenario blk
      _ -> pure ()
    threadDelay 1
    pointSlot <$> atomically (ChainDB.getTipPoint (nodeChainDB node))

-- | Run a node whose LeiosDB holds the scenario's endorser blocks, once the
-- slots of the blocks have passed, so none is from the future.
withScenarioNode :: Scenario -> (NodeUnderTest (IOSim s) -> IOSim s a) -> IOSim s a
withScenarioNode scenario k = do
  leiosDb <- newLeiosDBInMemory
  writeEbs leiosDb (scEbs scenario)
  withNodeOver leiosDb $ \node -> threadDelay 20 >> k node

-- | The blocks of the scenario, by hash.
scenarioBlocks :: Scenario -> Map (HeaderHash LeiosTestBlock) LeiosTestBlock
scenarioBlocks Scenario{scSteps} = Map.fromList [(blockHash blk, blk) | AddBlock blk <- scSteps]

-- | Add a block of the scenario after its predecessor.
addBlock :: NodeUnderTest (IOSim s) -> Scenario -> LeiosTestBlock -> IOSim s ()
addBlock node scenario blk = addBlocksAfter node predecessor [blk]
 where
  predecessor = case blockPrevHash blk of
    GenesisHash -> Origin
    BlockHash h -> NotOrigin (scenarioBlocks scenario Map.! h)

-- | For any scenario, a node-to-client client:
--
-- * gets each CertRB with exactly its endorser block's transactions,
-- * gets every other block as the node stores it,
-- * gets only what the ChainDB follower says, so the server sends no
--   rollbacks of its own, and
-- * ends with the node's chain.
prop_followsTheNodesChain :: Property
prop_followsTheNodesChain =
  checkCoverage $ forAll genScenario $ \scenario ->
    let Outcome{oFailures, oLabels, oClientChain, oNodeChain} = runSimOrThrow (runScenario scenario)
     in conjoin
          [ counterexample (unlines oFailures) (null oFailures)
          , counterexample "the client's chain is not the node's" $ oClientChain === oNodeChain
          ]
          & tabulate "events" oLabels
          & cover 10 ("rollback" `elem` oLabels) "the client rolled back"
          & cover 30 ("CertRB" `elem` oLabels) "the client got a CertRB"
          & cover 5 ("reconnect" `elem` oLabels) "the client reconnected"

data Outcome = Outcome
  { oFailures :: [String]
  , oLabels :: [String]
  , oClientChain :: [Point LeiosTestBlock]
  -- ^ Oldest first.
  , oNodeChain :: [Point LeiosTestBlock]
  -- ^ Oldest first.
  }

-- | The client, as the scenario runs.
data Client s = Client
  { cConn :: Conn s
  , cChain :: [Point LeiosTestBlock]
  -- ^ Newest first.
  , cFailures :: [String]
  -- ^ Newest first.
  , cLabels :: [String]
  -- ^ Newest first.
  }

-- | Run the scenario with a client that starts with no blocks, then let the
-- client catch up with the node.
runScenario :: Scenario -> IOSim s Outcome
runScenario scenario@Scenario{scSteps} =
  withScenarioNode scenario $ \node -> withRegistry $ \registry -> do
    conn <- connect node registry
    let client0 = Client{cConn = conn, cChain = [], cFailures = [], cLabels = []}
    client <- foldM (step node registry) client0 scSteps >>= catchUp
    disconnect (cConn client)
    nodeChain <-
      map (castPoint . blockPoint) . AF.toOldestFirst
        <$> atomically (ChainDB.getCurrentChain (nodeChainDB node))
    pure
      Outcome
        { oFailures = reverse (cFailures client)
        , oLabels = reverse (cLabels client)
        , oClientChain = reverse (cChain client)
        , oNodeChain = nodeChain
        }
 where
  step node registry client = \case
    AddBlock blk -> client <$ addBlock node scenario blk
    RequestNext n -> foldM (\c _ -> snd <$> next c) client [1 .. n]
    Reconnect back -> do
      disconnect (cConn client)
      conn <- connect node registry
      -- Then genesis, so there is always an intersection.
      (found, conn') <- findIntersect conn (take 3 (drop back (cChain client)) <> [GenesisPoint])
      pure
        client
          { cConn = conn'
          , cChain = maybe [] (\pt -> dropWhile (/= pt) (cChain client)) found
          , cLabels = "reconnect" : cLabels client
          }

  -- Ask until the client is at the node's tip and the node's chain stays.
  catchUp client =
    next client >>= \case
      (False, client') -> pure client'
      (True, client') -> catchUp client'

  -- Ask for one message, and check it. Whether there was one.
  next client = do
    (mMsg, conn) <- requestNext (cConn client)
    case mMsg of
      Nothing -> pure (False, client{cConn = conn})
      Just msg -> do
        followed <- takeFollowed conn
        pure (True, receive followed msg client{cConn = conn})

  receive followed msg client = case msg of
    Left pt ->
      client
        { cChain = dropWhile (/= pt) (cChain client)
        , cFailures =
            [ "rolled back to " <> show pt <> ", which the follower did not say"
            | followed /= Just (RolledBack pt)
            ]
              <> [ "rolled back to " <> show pt <> ", which is not on the client's chain"
                 | pt /= GenesisPoint
                 , pt `notElem` cChain client
                 ]
              <> cFailures client
        , cLabels =
            ["rollback" | not (null (cChain client)), take 1 (cChain client) /= [pt]] <> cLabels client
        }
    Right blk ->
      client
        { cChain = blockPoint blk : cChain client
        , cFailures = checkBlock followed blk (cChain client) <> cFailures client
        , cLabels = ["CertRB" | isJust (blockLeiosCert blk)] <> cLabels client
        }

  checkBlock followed blk chain =
    [ "sent " <> show (blockPoint blk) <> ", which the follower did not say"
    | followed /= Just (Forwarded (blockPoint blk))
    ]
      <> [ "sent " <> show (blockPoint blk) <> ", which does not extend the client's chain"
         | blockPrevHash blk /= maybe GenesisHash pointHash (listToMaybe chain)
         ]
      <> case Map.lookup (blockHash blk) (scenarioBlocks scenario) of
        Nothing -> ["sent " <> show (blockPoint blk) <> ", which the node never had"]
        Just stored
          | isJust (blockLeiosCert stored) ->
              [ "the CertRB at " <> show (blockPoint blk) <> " does not have its endorser block's transactions"
              | blk /= stored{ltbTxs = ebTxsCertifiedBy stored}
              ]
          | otherwise ->
              ["the block at " <> show (blockPoint blk) <> " is not as stored" | blk /= stored]

  -- The transactions of the endorser block the block's predecessor announced.
  ebTxsCertifiedBy blk = case blockPrevHash blk of
    GenesisHash -> []
    BlockHash h ->
      maybe [] snd $ Map.lookup h (scAnnounced scenario) >>= (`Map.lookup` scEbs scenario)

-- | The node adds 'gcChain' and waits until the LeiosDB has cleaned up old
-- endorser blocks. Then a new node-to-client client syncs from genesis.
--
-- Returns three things:
--
-- * the messages the client gets;
-- * whether the first endorser block is now immutable, which means the client
--   got its transactions from there;
-- * whether the clean-up deleted the endorser block that no block certifies.
syncAfterGc :: IOSim s ([Message], Bool, Bool)
syncAfterGc = do
  state <- StrictSTM.newTVarIO emptyInMemoryLeiosDb
  leiosDb <- newLeiosDBInMemoryWith state
  writeEbs leiosDb gcEbs
  withNodeOver leiosDb $ \node -> withRegistry $ \registry -> do
    -- Let the slots of the chain's blocks pass, so none is from the future.
    threadDelay 30
    addBlocks node gcChain
    -- Long enough for the copy to the ImmutableDB and for the delayed GC.
    threadDelay 100
    promoted <- withReader leiosDb $ \reader -> isImmutable reader (gcEbPoint 1)
    -- Reads of this point already go to the immutable partition, which never
    -- had this endorser block. So check the volatile partition directly.
    collected <- Map.notMember (gcEbPoint 3) . imVolatile <$> StrictSTM.readTVarIO state
    conn <- connect node registry
    messages <- allMessages conn
    pure (messages, promoted, collected)
 where
  allMessages conn =
    requestNext conn >>= \case
      (Nothing, conn') -> [] <$ disconnect conn'
      (Just msg, conn') -> (msg :) <$> allMessages conn'

-- | A chain of twenty blocks. Since k is 10, the first 10 blocks become
-- immutable.
--
-- Blocks 1, 3, 5, ..., 15 each announce an endorser block. The block right
-- after each one certifies that endorser block, except block 4: the endorser
-- block of block 3 is never certified.
gcChain :: [LeiosTestBlock]
gcChain = zipWith withLeios [1 ..] (take 20 (iterate successorLeiosBlock (firstLeiosBlock 1)))
 where
  withLeios :: Int -> LeiosTestBlock -> LeiosTestBlock
  withLeios i blk
    | odd i
    , i <= 15 =
        setAnnouncement
          (pointEbHash (gcEbPoint i))
          (encodeEndorserBlockSize (fst (gcEbs Map.! gcEbPoint i)))
          blk
    | even i, i /= 4, i <= 16 = setLeiosCert (certOf (rbHashOf (gcChain !! (i - 2))) [0, 1, 2]) blk
    | otherwise = blk

-- | The endorser block the block at this position of 'gcChain' announces, with
-- two transactions.
gcEbs :: Map LeiosPoint (EndorserBlock, [BS.ByteString])
gcEbs =
  Map.fromList
    [ (gcEbPoint i, (endorserBlockFromTxBytes (NE.fromList txs), txs))
    | i <- [1, 3 .. 15]
    , let txs = [BS.replicate 10 (fromIntegral i), BS.replicate 11 (fromIntegral i)]
    ]

-- | The block at position @i@ of 'gcChain' is in slot @i@.
gcEbPoint :: Int -> LeiosPoint
gcEbPoint i = MkLeiosPoint (fromIntegral i) (UnsafeHash (numbered i))

-- | What a client gets for each block of 'gcChain': each block that certifies
-- has the transactions of the endorser block its predecessor announced.
gcChainAsSent :: [LeiosTestBlock]
gcChainAsSent = zipWith asSent [1 :: Int ..] gcChain
 where
  asSent i blk
    | isJust (blockLeiosCert blk) = blk{ltbTxs = snd (gcEbs Map.! gcEbPoint (i - 1))}
    | otherwise = blk

-- | The node adds 'announcingA' and 'certifyingA', whose certificate ChainSel
-- verifies. For each new valid claim the ChainDB then passes on, its slot and
-- the endorser block its announcement names; and whether LeiosFetch is
-- fetching A.
certifiedIsFetched :: IOSim s ([(SlotNo, EndorserBlockHash)], Bool)
certifiedIsFetched = withNode $ \node -> do
  -- Let the slots of the chain's blocks pass, so none is from the future.
  threadDelay 20
  addBlocks node [announcingA, certifyingA]
  threadDelay 1
  validClaims <- atomically $ nodeNewLeiosValidClaims node
  outstanding <- readMVar (lfcOutstanding (lfkContext (getLeiosFetchKernel (nodeKernel node))))
  pure
    ( [ (leiosClaimSlot claim, announcementEbHash ann)
      | (claim, ann) <- Map.toList validClaims
      ]
    , isFocusedPoint pointA outstanding
    )

-- | The node holds endorser blocks A and B, with their transactions. The
-- chain's first block announces A, its second certifies A, and its third
-- announces B, which nothing certifies. Once the immutable tip has passed both
-- announcements and the GC has run, these are the bodies of A and B that the
-- LeiosDB still holds.
bodiesAfterGc :: IOSim s (Maybe (Serialised EndorserBlock), Maybe (Serialised EndorserBlock))
bodiesAfterGc = do
  leiosDb <- newLeiosDBInMemory
  withWriter leiosDb $ \writer ->
    forM_ [(pointA, ebA, txA), (pointB, ebB, txB)] $ \(point, eb, tx) -> do
      void $ await =<< writeEbBody writer point eb mempty mempty
      void $ await =<< writeTxs writer point (Map.singleton 0 tx)
  withNodeOver leiosDb $ \node -> do
    -- Let the slots of the chain's blocks pass, so none is from the future.
    threadDelay 20
    addBlocks node immutableChain
    -- Long enough for the copy to the ImmutableDB and for the delayed GC.
    threadDelay 100
    withReader leiosDb $ \reader ->
      (,)
        <$> lookupEbBody reader pointA
        <*> lookupEbBody reader pointB

-- | Sixteen blocks: as k is 10, the immutable tip is the sixth, past the
-- announcements of A and B, and past the block certifying A.
immutableChain :: [LeiosTestBlock]
immutableChain = take 16 $ announcingA : certifyingA : iterate successorLeiosBlock announcingB

-- | What the LeiosDB holds of A after a crash
data AOnRestart
  = -- | Nothing
    LostA
  | -- | Its promoted closure
    KeptA

-- | The node adds the chain, which certifies A at the given point, over a
-- LeiosDB holding A's closure there, so A is promoted. Then it restarts after a
-- crash over a LeiosDB holding the given part of A. Its ImmutableDB tip after
-- the restart, and whether the LeiosDB then holds A's closure.
afterCrash ::
  [LeiosTestBlock] -> LeiosPoint -> AOnRestart -> IOSim s (Point LeiosTestBlock, Bool)
afterCrash chain point aOnRestart = do
  nodeDBs <- emptyNodeDBs
  leiosDb <- newLeiosDBInMemory
  writeClosureOfA leiosDb
  withNodeOverDBs nodeDBs leiosDb $ \node -> do
    -- Let the slots of the chain's blocks pass, so none is from the future.
    threadDelay 30
    addBlocks node chain
    -- Long enough for the copy to the ImmutableDB and for the delayed GC.
    threadDelay 100
  leiosDb' <- case aOnRestart of
    KeptA -> pure leiosDb
    LostA -> newLeiosDBInMemory
  withNodeOverDBsAfterUncleanShutdown nodeDBs leiosDb' $ \node ->
    (,)
      <$> atomically (castPoint . AF.anchorPoint <$> ChainDB.getCurrentChain (nodeChainDB node))
      <*> withReader leiosDb' (\reader -> isJust <$> lookupEbClosure reader point)
 where
  writeClosureOfA db =
    withWriter db $ \writer -> do
      void $ await =<< writeEbBody writer point ebA mempty mempty
      void $ await =<< writeTxs writer point (Map.singleton 0 txA)

-- | The node adds 'twoCertifiedChain' over a LeiosDB holding the closures of
-- A and B, so both are promoted, and restarts after a crash over a LeiosDB that
-- lost A's row but kept B's promoted one, as from a damaged file. The
-- ImmutableDB tip after the restart, whether the immutable partition still
-- holds B, and whether A's closure lands when fetched again.
lostRowBeforeAnother :: IOSim s (Point LeiosTestBlock, Bool, Bool)
lostRowBeforeAnother = do
  nodeDBs <- emptyNodeDBs
  leiosDb <- newLeiosDBInMemory
  writeClosure leiosDb pointA ebA txA
  writeClosure leiosDb pointB ebB txB
  withNodeOverDBs nodeDBs leiosDb $ \node -> do
    -- Let the slots of the chain's blocks pass, so none is from the future.
    threadDelay 30
    addBlocks node twoCertifiedChain
    -- Long enough for the copy to the ImmutableDB and for the delayed GC.
    threadDelay 100
  damaged <- newLeiosDBInMemory
  writeClosure damaged pointB ebB txB
  leiosDbPromoteToImmutable damaged (blockSlot certifyingB) [pointB]
  withNodeOverDBsAfterUncleanShutdown nodeDBs damaged $ \node -> do
    immTip <- atomically (castPoint . AF.anchorPoint <$> ChainDB.getCurrentChain (nodeChainDB node))
    keptB <- withReader damaged (\reader -> isImmutable reader pointB)
    writeClosure damaged pointA ebA txA
    landedA <- withReader damaged (\reader -> isJust <$> lookupEbClosure reader pointA)
    pure (immTip, keptB, landedA)
 where
  writeClosure db point eb tx =
    withWriter db $ \writer -> do
      void $ await =<< writeEbBody writer point eb mempty mempty
      void $ await =<< writeTxs writer point (Map.singleton 0 tx)

-- | 'immutableChain', but its fourth block certifies B. With sixteen blocks,
-- the immutable tip is past both certificates.
twoCertifiedChain :: [LeiosTestBlock]
twoCertifiedChain =
  [announcingA, certifyingA, announcingB, certifyingB]
    ++ take 12 (drop 1 (iterate successorLeiosBlock certifyingB))

certifyingB :: LeiosTestBlock
certifyingB =
  setLeiosCert (certOf (rbHashOf announcingB) [0, 1, 2]) (successorLeiosBlock announcingB)

-- | 'immutableChain', but announcing A in slot 9 and certifying it in slot 10,
-- where the ImmutableDB's second chunk starts, as its chunks span ten slots.
-- With 24 blocks, the immutable tip is in slot 14.
chunkStartChain :: [LeiosTestBlock]
chunkStartChain =
  prefix
    ++ [chunkStartAnnouncingA, certifying]
    ++ take 14 (drop 1 (iterate successorLeiosBlock certifying))
 where
  prefix = take 8 (iterate successorLeiosBlock (firstLeiosBlock 2))
  certifying =
    setLeiosCert
      (certOf (rbHashOf chunkStartAnnouncingA) [0, 1, 2])
      (successorLeiosBlock chunkStartAnnouncingA)

-- | The block of 'chunkStartChain' announcing A, in slot 9.
chunkStartAnnouncingA :: LeiosTestBlock
chunkStartAnnouncingA =
  setAnnouncement
    (pointEbHash pointA)
    (encodeEndorserBlockSize ebA)
    (iterate successorLeiosBlock (firstLeiosBlock 2) !! 8)

chunkStartPointA :: LeiosPoint
chunkStartPointA = pointA{pointSlotNo = blockSlot chunkStartAnnouncingA}

-- | Add the blocks with the given action, then report why the ChainDB judges
-- the given block invalid, if it does.
whyInvalid ::
  (NodeUnderTest (IOSim s) -> IOSim s ()) ->
  LeiosTestBlock ->
  IOSim s (Maybe (ExtValidationError LeiosTestBlock))
whyInvalid add blk = withNode $ \node -> do
  -- Let the slots of the blocks pass, so none is from the future.
  threadDelay 20
  add node
  threadDelay 1
  isInvalid <- atomically $ forgetFingerprint <$> ChainDB.getIsInvalidBlock (nodeChainDB node)
  pure $ isInvalid (blockHash blk)

-- | The node adds 'announcingA' and 'certifyingA', restarts, and then adds
-- 'certifyingA' again. Whether the ChainDB holds 'certifyingA' before the
-- restart, after it, and after the second add.
--
-- Without A's transactions, 'certifyingA' is parked and so not on the
-- selection.
heldAcrossRestart :: WhatOfA -> IOSim s (Bool, Bool, Bool)
heldAcrossRestart whatOfA = do
  nodeDBs <- emptyNodeDBs
  leiosDb <- newLeiosDBInMemory
  withWriter leiosDb $ \writer -> do
    void $ await =<< writeEbBody writer pointA ebA mempty mempty
    case whatOfA of
      BodyOfA -> pure ()
      ClosureOfA ->
        void $
          await
            =<< writeTxs
              writer
              pointA
              (Map.singleton 0 txA)
  beforeRestart <- withNodeOverDBs nodeDBs leiosDb $ \node -> do
    -- Let the slots of the chain's blocks pass, so none is from the future.
    threadDelay 20
    addBlocks node [announcingA, certifyingA]
    threadDelay 1
    holds node
  withNodeOverDBs nodeDBs leiosDb $ \node -> do
    afterRestart <- holds node
    addBlocksAfter node (NotOrigin announcingA) [certifyingA]
    threadDelay 1
    afterAddingAgain <- holds node
    pure (beforeRestart, afterRestart, afterAddingAgain)
 where
  holds node = atomically $ ($ blockPoint certifyingA) <$> ChainDB.getIsFetched (nodeChainDB node)

-- | What the LeiosDB holds of A
data WhatOfA
  = -- | Its body, but not its transactions
    BodyOfA
  | -- | Its body and its transactions
    ClosureOfA

-- | 'certifyingA', except a minority made its certificate.
minorityCertifyingA :: LeiosTestBlock
minorityCertifyingA =
  setLeiosCert (certOf (rbHashOf announcingA) [0]) (successorLeiosBlock announcingA)

-- | A sibling of 'certifyingA', making the same claim, with a certificate a
-- minority made.
minoritySibling :: LeiosTestBlock
minoritySibling =
  setLeiosCert (certOf (rbHashOf announcingA) [0]) (forkLeiosBlock certifyingA)

-- | Add 'certifyingA', which establishes its claim, and then 'minoritySibling'.
addSibling :: NodeUnderTest (IOSim s) -> IOSim s ()
addSibling node = do
  addBlocks node [announcingA, certifyingA]
  addBlocksAfter node (NotOrigin announcingA) [minoritySibling]

rbHashOf :: LeiosTestBlock -> RankingBlockHash
rbHashOf = toRankingBlockHash (Proxy @LeiosTestBlock) . blockHash

pointA, pointB :: LeiosPoint
pointA = MkLeiosPoint (blockSlot announcingA) (UnsafeHash (SBS.replicate 32 1))
pointB = MkLeiosPoint (blockSlot announcingB) (UnsafeHash (SBS.replicate 32 2))

-- | The first block, which announces A; the second, which certifies A; and
-- the third, which announces B.
announcingA, certifyingA, announcingB :: LeiosTestBlock
announcingA = setAnnouncement (pointEbHash pointA) (encodeEndorserBlockSize ebA) (firstLeiosBlock 1)
certifyingA =
  setLeiosCert (certOf (rbHashOf announcingA) [0, 1, 2]) (successorLeiosBlock announcingA)
announcingB =
  setAnnouncement (pointEbHash pointB) (encodeEndorserBlockSize ebB) (successorLeiosBlock certifyingA)

-- | A and B each name one transaction of ten bytes.
ebA, ebB :: EndorserBlock
ebA = endorserBlockFromTxBytes (txA :| [])
ebB = endorserBlockFromTxBytes (txB :| [])

txA, txB :: BS.ByteString
txA = BS.replicate 10 1
txB = BS.replicate 10 2

-- | The chain announces A and then certifies it, while the LeiosDB holds A's
-- body but not its transactions. The tip of the selected chain before they
-- arrive and the node emits their acquisition, and after.
tipsAroundClosure :: IOSim s (Point LeiosTestBlock, Point LeiosTestBlock)
tipsAroundClosure = withNode $ \node -> do
  let leiosDb = getLeiosDB (nodeKernel node)
      chainDB = nodeChainDB node
  withWriter leiosDb $ \writer -> do
    void $ await =<< writeEbBody writer pointA ebA mempty mempty
  -- Let the slots of the chain's blocks pass, so none is from the future.
  threadDelay 20
  addBlocks node [announcingA, certifyingA]
  threadDelay 1
  tipBefore <- atomically $ ChainDB.getTipPoint chainDB
  withWriter leiosDb $ \writer ->
    void $
      await
        =<< writeTxs
          writer
          pointA
          ( Map.fromList
              [ (offset, BS.replicate (fromIntegral size) 0)
              | (offset, (_txHash, size)) <- zip [0 ..] (endorserBlockReferences ebA)
              ]
          )
  atomically $
    emitLeiosAcquisition (nodeLeiosAcquisitions node) (AcquiredEbTxs pointA)
  threadDelay 1
  tipAfter <- atomically $ ChainDB.getTipPoint chainDB
  pure (tipBefore, tipAfter)

-- | As 'tipsAroundClosure', except that the LeiosDB holds A's closure before
-- the node starts. The tip of the selected chain.
tipWithClosureBeforeStart :: IOSim s (Point LeiosTestBlock)
tipWithClosureBeforeStart = do
  leiosDb <- newLeiosDBInMemory
  withWriter leiosDb $ \writer -> do
    void $ await =<< writeEbBody writer pointA ebA mempty mempty
    void $
      await
        =<< writeTxs
          writer
          pointA
          (Map.singleton 0 txA)
  withNodeOver leiosDb $ \node -> do
    -- Let the slots of the chain's blocks pass, so none is from the future.
    threadDelay 20
    addBlocks node [announcingA, certifyingA]
    threadDelay 1
    atomically $ ChainDB.getTipPoint (nodeChainDB node)
