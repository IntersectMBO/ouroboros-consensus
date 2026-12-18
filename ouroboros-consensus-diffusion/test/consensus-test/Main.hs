module Main (main) where

import qualified Test.Consensus.BlockTree.Tests (tests)
import qualified Test.Consensus.DBLock (tests)
import qualified Test.Consensus.GSM (tests)
import qualified Test.Consensus.GSM.PeerState (tests)
import qualified Test.Consensus.Genesis.TestSuite.SmallKey.Tests (tests)
import qualified Test.Consensus.Genesis.Tests (tests)
import qualified Test.Consensus.HardFork.Combinator (tests)
import qualified Test.Consensus.Leios.AcquiredEbs (tests)
import qualified Test.Consensus.Leios.Cert (tests)
import qualified Test.Consensus.Leios.ChainDB (tests)
import qualified Test.Consensus.Leios.Forge (tests)
import qualified Test.Consensus.Leios.LeiosFetch (tests)
import qualified Test.Consensus.Leios.LeiosNotify (tests)
import qualified Test.Consensus.Leios.LocalChainSync.Node (tests)
import qualified Test.Consensus.Leios.Relay (tests)
import qualified Test.Consensus.Leios.TxCache (tests)
import qualified Test.Consensus.Leios.ValidClaims (tests)
import qualified Test.Consensus.Leios.VoteState (tests)
import qualified Test.Consensus.Leios.Voting (tests)
import qualified Test.Consensus.Node.Recovery (tests)
import qualified Test.Consensus.NodeKernel (tests)
import qualified Test.Consensus.PeerSimulator.Tests (tests)
import qualified Test.Consensus.PointSchedule.Shrinking.Tests (tests)
import qualified Test.Consensus.PointSchedule.Tests (tests)
import Test.Tasty
import Test.Util.TestEnv
  ( defaultMainWithTestEnv
  , defaultTestEnvConfig
  )

main :: IO ()
main = defaultMainWithTestEnv defaultTestEnvConfig tests

tests :: TestTree
tests =
  testGroup
    "ouroboros-consensus"
    [ Test.Consensus.DBLock.tests
    , testGroup
        "HardFork"
        [ testGroup
            "Combinator"
            [ Test.Consensus.HardFork.Combinator.tests
            ]
        ]
    , Test.Consensus.Genesis.Tests.tests
    , testGroup "GSM" Test.Consensus.GSM.tests
    , Test.Consensus.GSM.PeerState.tests
    , Test.Consensus.PeerSimulator.Tests.tests
    , Test.Consensus.PointSchedule.Shrinking.Tests.tests
    , Test.Consensus.PointSchedule.Tests.tests
    , Test.Consensus.BlockTree.Tests.tests
    , Test.Consensus.Genesis.TestSuite.SmallKey.Tests.tests
    , Test.Consensus.Leios.Cert.tests
    , Test.Consensus.Leios.ValidClaims.tests
    , Test.Consensus.Leios.AcquiredEbs.tests
    , Test.Consensus.Leios.ChainDB.tests
    , Test.Consensus.Leios.Forge.tests
    , Test.Consensus.Leios.LeiosFetch.tests
    , Test.Consensus.Leios.LeiosNotify.tests
    , Test.Consensus.Leios.LocalChainSync.Node.tests
    , Test.Consensus.Leios.Relay.tests
    , Test.Consensus.Leios.VoteState.tests
    , Test.Consensus.Leios.Voting.tests
    , Test.Consensus.Node.Recovery.tests
    , Test.Consensus.NodeKernel.tests
    , Test.Consensus.Leios.TxCache.tests
    ]
