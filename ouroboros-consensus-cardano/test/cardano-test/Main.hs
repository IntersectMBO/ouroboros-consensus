module Main (main) where

import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import qualified Test.Consensus.Cardano.Capacity (tests)
import qualified Test.Consensus.Cardano.DiffusionPipelining
import qualified Test.Consensus.Cardano.FreshMax
import Test.Consensus.Cardano.GenCDDLs
import qualified Test.Consensus.Cardano.Golden
import qualified Test.Consensus.Cardano.LeiosCertifiable
import qualified Test.Consensus.Cardano.LeiosFetch
import qualified Test.Consensus.Cardano.LeiosNotify
import qualified Test.Consensus.Cardano.LocalTxMonitorTx
import qualified Test.Consensus.Cardano.MiniProtocol.ChainSync.Server
import qualified Test.Consensus.Cardano.MiniProtocol.LocalTxSubmission.Server
import qualified Test.Consensus.Cardano.Serialisation (tests)
import qualified Test.Consensus.Cardano.Show ()
import qualified Test.Consensus.Cardano.SupportedNetworkProtocolVersion
import qualified Test.Consensus.Cardano.SupportsSanityCheck
import qualified Test.Consensus.Cardano.Translation (forecastTests, tests)
import qualified Test.Consensus.Cardano.TxId (tests)
import Test.Tasty
import qualified Test.ThreadNet.AllegraMary
import qualified Test.ThreadNet.Cardano
import qualified Test.ThreadNet.Leios
import qualified Test.ThreadNet.MaryAlonzo
import qualified Test.ThreadNet.ShelleyAllegra
import Test.Util.TestEnv
  ( defaultMainWithTestEnv
  , defaultTestEnvConfig
  )

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  defaultMainWithTestEnv defaultTestEnvConfig tests

tests :: TestTree
tests =
  testGroup
    "cardano"
    [ Test.Consensus.Cardano.Capacity.tests
    , Test.Consensus.Cardano.DiffusionPipelining.tests
    , withCDDLs $
        testGroup
          "Serialisation"
          [ Test.Consensus.Cardano.Golden.tests
          , Test.Consensus.Cardano.LeiosFetch.tests
          , Test.Consensus.Cardano.LeiosNotify.tests
          , Test.Consensus.Cardano.LocalTxMonitorTx.tests
          , Test.Consensus.Cardano.Serialisation.tests
          ]
    , Test.Consensus.Cardano.SupportedNetworkProtocolVersion.tests
    , Test.Consensus.Cardano.SupportsSanityCheck.tests
    , Test.Consensus.Cardano.LeiosCertifiable.tests
    , Test.Consensus.Cardano.FreshMax.tests
    , Test.ThreadNet.AllegraMary.tests
    , Test.ThreadNet.Cardano.tests
    , Test.ThreadNet.Leios.tests
    , Test.ThreadNet.MaryAlonzo.tests
    , Test.ThreadNet.ShelleyAllegra.tests
    , Test.Consensus.Cardano.MiniProtocol.ChainSync.Server.tests
    , Test.Consensus.Cardano.MiniProtocol.LocalTxSubmission.Server.tests
    , Test.Consensus.Cardano.Translation.tests
    , Test.Consensus.Cardano.Translation.forecastTests
    , Test.Consensus.Cardano.TxId.tests
    ]
