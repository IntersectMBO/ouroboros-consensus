{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | ThreadNet test of the hard fork from Conway into Dijkstra, which also
-- switches the protocol from Praos to Praos2.
module Test.ThreadNet.ConwayDijkstra (tests) where

import qualified Cardano.Chain.Common as CC.Common
import qualified Cardano.Chain.Genesis as CC.Genesis
import qualified Cardano.Chain.Update as CC.Update
import Cardano.Ledger.Api (DijkstraEra, eraProtVerLow)
import Cardano.Ledger.BaseTypes
  ( Nonce (NeutralNonce)
  , ProtVer (..)
  , knownNonZeroBounded
  )
import Cardano.Protocol.Crypto (StandardCrypto)
import Cardano.Protocol.TPraos.OCert (KESPeriod (..))
import Cardano.Slotting.Slot (EpochNo (..), SlotNo (..))
import Cardano.Slotting.Time (SlotLength, slotLengthFromSec)
import Control.Monad (replicateM)
import qualified Control.Tracer as Tracer
import Data.Function ((&))
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Word (Word64)
import Ouroboros.Consensus.Cardano.Block
  ( CardanoBlock
  , pattern BlockConway
  , pattern BlockDijkstra
  )
import Ouroboros.Consensus.Cardano.Condense ()
import Ouroboros.Consensus.Cardano.Node
  ( CardanoHardForkTrigger (..)
  , CardanoHardForkTriggers (..)
  )
import Ouroboros.Consensus.Config (SecurityParam (..))
import Ouroboros.Consensus.Node.ProtocolInfo (NumCoreNodes (..))
import Ouroboros.Consensus.NodeId (CoreNodeId (..))
import Ouroboros.Consensus.Protocol.PBFT (PBftSignatureThreshold (..))
import Ouroboros.Consensus.Shelley.HFEras ()
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Ouroboros.Consensus.Shelley.Node (ShelleyGenesis (..))
import qualified Ouroboros.Network.Mock.Chain as Chain
import System.FS.API (SomeHasFS (..))
import qualified System.FS.Sim.MockFS as MockFS
import qualified System.FS.Sim.STM as Sim
import Test.Consensus.Byron.BlockTxs ()
import Test.Consensus.Cardano.ProtocolInfo
  ( Era (Conway)
  , hardForkInto
  , mkTestProtocolInfo
  )
import Test.Consensus.Shelley.BlockTxs ()
import Test.QuickCheck
  ( Property
  , conjoin
  , counterexample
  , (==>)
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)
import Test.ThreadNet.General
  ( PreparationLeadSlots (..)
  , TestConfig (..)
  , TestConfigB (..)
  , TestConfigMB (..)
  , TestOutput (..)
  , noCalcMessageDelay
  , runTestNetworkWith
  )
import qualified Test.ThreadNet.Infra.Byron as Byron
import Test.ThreadNet.Infra.Shelley
  ( DecentralizationParam (..)
  , genCoreNode
  , mkGenesisConfig
  , mkKesConfig
  )
import Test.ThreadNet.Leios (infiniteRespendTxs)
import Test.ThreadNet.Network
  ( NodeOutput (..)
  , TestNodeInitialization (..)
  )
import Test.ThreadNet.TxGen.Cardano (CardanoTxGenExtra (..))
import Test.ThreadNet.Util.NodeJoinPlan (trivialNodeJoinPlan)
import Test.ThreadNet.Util.NodeRestarts (noRestarts)
import Test.ThreadNet.Util.NodeToNodeVersion (newestVersion)
import Test.ThreadNet.Util.NodeTopology (meshNodeTopology)
import Test.ThreadNet.Util.Seed (Seed (..), runGen)
import Test.Util.BlockTxs (extractTxs)
import Test.Util.HardFork.Future (Future (EraFinal))
import Test.Util.Slots (NumSlots (..))
import Test.Util.TestEnv (adjustQuickCheckTests)

tests :: TestTree
tests =
  testGroup "ThreadNet Conway/Dijkstra" $
    [ adjustQuickCheckTests (`div` 10) $
        testProperty "three nodes fork from Conway into Dijkstra" propConwayDijkstra
    ]

-- | Three nodes start in Conway, fork into Dijkstra at the first epoch
-- boundary, and submit transactions throughout, so that the mempool carries
-- some across the fork.
--
-- Every node must end on the same chain and accept every block of it, and
-- the chain must hold blocks with transactions of both eras, Conway ones
-- first.
propConwayDijkstra :: Seed -> Property
propConwayDijkstra seed =
  -- A leader schedule too thin to forge 'minBlocks' leaves an era nearly
  -- empty, so such a run tests next to nothing.
  length chain >= minBlocks ==>
    conjoin
      [ all (Map.null . nodeOutputInvalids) nodeOutputs
          & counterexample
            ("invalid blocks: " <> show (Map.keys . nodeOutputInvalids <$> nodeOutputs))
      , all ((== chain) . nodeChain) nodeOutputs
          & counterexample "the nodes ended on different chains"
      , all isDijkstra (dropWhile isConway chain)
          & counterexample "a block of another era than Conway or Dijkstra, or Conway after Dijkstra"
      , any (\blk -> isConway blk && hasTxs blk) chain
          & counterexample "no Conway block carries a transaction"
      , any (\blk -> isDijkstra blk && hasTxs blk) chain
          & counterexample "no Dijkstra block carries a transaction"
      ]
      & counterexample ("eras: " <> show (eraName <$> chain))
 where
  nodeOutputs = Map.elems (testOutputNodes testOutput)

  nodeChain = Chain.toOldestFirst . nodeOutputFinalChain

  chain = case nodeOutputs of
    nodeOutput : _ -> nodeChain nodeOutput
    [] -> []

  hasTxs = not . null . extractTxs

  testOutput = runThreadNet seed (NumCoreNodes 3) (NumSlots 200)

isConway :: CardanoBlock StandardCrypto -> Bool
isConway = \case
  BlockConway{} -> True
  _ -> False

isDijkstra :: CardanoBlock StandardCrypto -> Bool
isDijkstra = \case
  BlockDijkstra{} -> True
  _ -> False

eraName :: CardanoBlock StandardCrypto -> String
eraName blk
  | isConway blk = "Conway"
  | isDijkstra blk = "Dijkstra"
  | otherwise = "other"

-- * Running the network

-- | Run that many nodes from genesis, each connected to all others. They are
-- in Conway from the start and fork into Dijkstra at the first epoch boundary.
runThreadNet :: Seed -> NumCoreNodes -> NumSlots -> TestOutput (CardanoBlock StandardCrypto)
runThreadNet initSeed numCoreNodes numSlots =
  runTestNetworkWith
    OneSlotBefore
    TestConfig
      { numSlots
      , numCoreNodes
      , nodeTopology = meshNodeTopology numCoreNodes
      , initSeed
      , txLogicVersion = minBound
      }
    TestConfigB
      { forgeEbbEnv = Nothing
      , future = EraFinal slotLength (sgEpochLength shelleyGenesis)
      , messageDelay = noCalcMessageDelay
      , nodeJoinPlan = trivialNodeJoinPlan numCoreNodes
      , nodeRestarts = noRestarts
      , txGenExtra =
          CardanoTxGenExtra
            { ctgeByronGenesisKeys = generatedSecretsByron
            , ctgeNetworkMagic =
                CC.Common.makeNetworkMagic $
                  CC.Genesis.configProtocolMagic genesisByron
            , ctgeShelleyCoreNodes = coreNodes
            , ctgeExtraTxGen = \slot coreNode _pparams utxo ->
                -- A transaction the mempool takes in just before the end of
                -- the run would never be forged.
                if unSlotNo slot `mod` expectedBlockInterval /= 0
                  || unSlotNo slot > unNumSlots numSlots - 20
                  then pure []
                  else pure $ take 1 $ infiniteRespendTxs coreNode utxo
            }
      , version = newestVersion (Proxy @(CardanoBlock StandardCrypto))
      }
    TestConfigMB
      { nodeInfo = \coreNodeId@(CoreNodeId nid) -> do
          fs <- SomeHasFS <$> Sim.simHasFS' MockFS.empty
          (protocolInfo, blockForging) <-
            mkTestProtocolInfo
              fs
              (coreNodeId, coreNodes !! fromIntegral nid)
              shelleyGenesis
              (CC.Update.ProtocolVersion 0 0 0)
              NeutralNonce
              genesisByron
              generatedSecretsByron
              (Just $ PBftSignatureThreshold 1)
              dijkstraProtVer
              (hardForkInto Conway)
                { triggerHardForkDijkstra = CardanoTriggerHardForkAtEpoch (EpochNo 1)
                }
          pure
            TestNodeInitialization
              { tniProtocolInfo = protocolInfo
              , tniCrucialTxs = []
              , tniBlockForging = blockForging Tracer.nullTracer
              }
      , mkRekeyM = Nothing
      }
 where
  coreNodes =
    runGen initSeed $
      replicateM (fromIntegral n) $
        genCoreNode (KESPeriod 0)
   where
    NumCoreNodes n = numCoreNodes

  (genesisByron, generatedSecretsByron) =
    Byron.generateGenesisConfig slotLength $
      Byron.byronPBftParams securityParam numCoreNodes

  shelleyGenesis =
    mkGenesisConfig
      dijkstraProtVer
      securityParam
      activeSlotCoeff
      (DecentralizationParam 0)
      maxLovelaceSupply
      slotLength
      (mkKesConfig (Proxy @StandardCrypto) numSlots)
      coreNodes

  expectedBlockInterval = truncate $ 1 / activeSlotCoeff

-- * Fixtures

-- | The protocol version of the whole run: the nodes skip the earlier eras
-- and fork into Dijkstra by epoch, not by version.
dijkstraProtVer :: ProtVer
dijkstraProtVer = ProtVer (eraProtVerLow @DijkstraEra) 0

-- | Small enough for an epoch, @10 * k / f@ slots, to end well within a run.
-- Large enough that a run hardly ever goes without a leader for the stability
-- window, @3 * k / f@ slots, after which the chain halts.
securityParam :: SecurityParam
securityParam = SecurityParam $ knownNonZeroBounded @3

-- | The fewest blocks a run needs for its checks to mean something. At
-- 'activeSlotCoeff', the 200 slots of a run hold about fifty.
minBlocks :: Int
minBlocks = 20

activeSlotCoeff :: Rational
activeSlotCoeff = 1 / 4

slotLength :: SlotLength
slotLength = slotLengthFromSec 1

maxLovelaceSupply :: Word64
maxLovelaceSupply = 100_000_000_000_000
