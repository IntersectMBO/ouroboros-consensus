module Main (main) where

import qualified Test.Consensus.Shelley.Coherence (tests)
import qualified Test.Consensus.Shelley.EndorserBlock (tests)
import qualified Test.Consensus.Shelley.Forge (tests)
import qualified Test.Consensus.Shelley.GenBlockTx (tests)
import qualified Test.Consensus.Shelley.Golden (tests)
import qualified Test.Consensus.Shelley.Integrity (tests)
import qualified Test.Consensus.Shelley.LedgerTables (tests)
import qualified Test.Consensus.Shelley.LocalTxMonitorTx (tests)
import qualified Test.Consensus.Shelley.Peras (tests)
import qualified Test.Consensus.Shelley.Serialisation (tests)
import qualified Test.Consensus.Shelley.SupportedNetworkProtocolVersion (tests)
import Test.Tasty
import qualified Test.ThreadNet.Shelley (tests)
import Test.Util.TestEnv
  ( defaultMainWithTestEnv
  , defaultTestEnvConfig
  )

main :: IO ()
main = defaultMainWithTestEnv defaultTestEnvConfig tests

tests :: TestTree
tests =
  testGroup
    "shelley"
    [ Test.Consensus.Shelley.Coherence.tests
    , Test.Consensus.Shelley.EndorserBlock.tests
    , Test.Consensus.Shelley.Forge.tests
    , Test.Consensus.Shelley.GenBlockTx.tests
    , Test.Consensus.Shelley.Golden.tests
    , Test.Consensus.Shelley.Integrity.tests
    , Test.Consensus.Shelley.LedgerTables.tests
    , Test.Consensus.Shelley.LocalTxMonitorTx.tests
    , Test.Consensus.Shelley.Peras.tests
    , Test.Consensus.Shelley.Serialisation.tests
    , Test.Consensus.Shelley.SupportedNetworkProtocolVersion.tests
    , Test.ThreadNet.Shelley.tests
    ]
