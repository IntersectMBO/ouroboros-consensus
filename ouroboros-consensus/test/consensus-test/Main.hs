{-# OPTIONS_GHC -Wno-unused-imports #-}

module Main (main) where

import qualified Test.Consensus.BlockchainTime.Simple (tests)
import qualified Test.Consensus.Committee.Class (tests)
import qualified Test.Consensus.Committee.EveryoneVotes (tests)
import qualified Test.Consensus.Committee.TestCrypto (tests)
import qualified Test.Consensus.Committee.WFALS (tests)
import qualified Test.Consensus.HardFork.Forecast (tests)
import qualified Test.Consensus.HardFork.History (tests)
import qualified Test.Consensus.HardFork.Summary (tests)
import qualified Test.Consensus.HeaderValidation (tests)
import qualified Test.Consensus.Ledger.Tables.Diff (tests)
import qualified Test.Consensus.Leios.AdaptiveEndorsements (tests)
import qualified Test.Consensus.Leios.FreshBytes (tests)
import qualified Test.Consensus.Mempool (tests)
import qualified Test.Consensus.Mempool.Capacity (tests)
import qualified Test.Consensus.Mempool.Fairness (tests)
import qualified Test.Consensus.Mempool.Query (tests)
import qualified Test.Consensus.Mempool.StateMachine (tests)
import qualified Test.Consensus.MiniProtocol.BlockFetch.Client (tests)
import qualified Test.Consensus.MiniProtocol.ChainSync.CSJ (tests)
import qualified Test.Consensus.MiniProtocol.ChainSync.Client (tests)
import qualified Test.Consensus.MiniProtocol.LocalStateQuery.Server (tests)
import qualified Test.Consensus.MiniProtocol.ObjectDiffusion.PerasCert.Smoke (tests)
import qualified Test.Consensus.MiniProtocol.ObjectDiffusion.PerasVote.Smoke (tests)
import qualified Test.Consensus.MiniProtocol.ObjectDiffusion.Smoke (tests)
import qualified Test.Consensus.Peras.Cert.Inclusion (tests)
import qualified Test.Consensus.Peras.Cert.V1 (tests)
import qualified Test.Consensus.Peras.Serialisation (tests)
import qualified Test.Consensus.Peras.Voting.Adapter (tests)
import qualified Test.Consensus.Peras.Voting.Rules (tests)
import qualified Test.Consensus.Peras.Voting.V1 (tests)
import qualified Test.Consensus.Peras.WeightSnapshot (tests)
import qualified Test.Consensus.Util.Bitmap (tests)
import qualified Test.Consensus.Util.MonadSTM.NormalForm (tests)
import qualified Test.Consensus.Util.NonEmptyBitmap (tests)
import qualified Test.Consensus.Util.Pred (tests)
import qualified Test.Consensus.Util.SparseBitmap (tests)
import qualified Test.Consensus.Util.TimeBoundedLoop (tests)
import qualified Test.Consensus.Util.Versioned (tests)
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
    [ Test.Consensus.BlockchainTime.Simple.tests
    , testGroup
        "Committee"
        [ Test.Consensus.Committee.WFALS.tests
        , Test.Consensus.Committee.EveryoneVotes.tests
        , Test.Consensus.Committee.Class.tests
        , Test.Consensus.Committee.TestCrypto.tests
        ]
    , Test.Consensus.HeaderValidation.tests
    , Test.Consensus.Leios.AdaptiveEndorsements.tests
    , testGroup "Leios" [Test.Consensus.Leios.FreshBytes.tests]
    , Test.Consensus.MiniProtocol.BlockFetch.Client.tests
    , Test.Consensus.MiniProtocol.ChainSync.CSJ.tests
    , Test.Consensus.MiniProtocol.ChainSync.Client.tests
    , Test.Consensus.MiniProtocol.ObjectDiffusion.Smoke.tests
    , Test.Consensus.MiniProtocol.ObjectDiffusion.PerasCert.Smoke.tests
    , Test.Consensus.MiniProtocol.ObjectDiffusion.PerasVote.Smoke.tests
    , Test.Consensus.MiniProtocol.LocalStateQuery.Server.tests
    , testGroup
        "Mempool"
        [ Test.Consensus.Mempool.tests
        , Test.Consensus.Mempool.Capacity.tests
        , Test.Consensus.Mempool.Fairness.tests
        , Test.Consensus.Mempool.Query.tests
        , Test.Consensus.Mempool.StateMachine.tests
        ]
    , testGroup
        "Peras"
        [ Test.Consensus.Peras.Cert.Inclusion.tests
        , Test.Consensus.Peras.Cert.V1.tests
        , Test.Consensus.Peras.Voting.Adapter.tests
        , Test.Consensus.Peras.Voting.Rules.tests
        , Test.Consensus.Peras.Voting.V1.tests
        , Test.Consensus.Peras.WeightSnapshot.tests
        , Test.Consensus.Peras.Serialisation.tests
        ]
    , Test.Consensus.Util.Bitmap.tests
    , Test.Consensus.Util.MonadSTM.NormalForm.tests
    , Test.Consensus.Util.Versioned.tests
    , Test.Consensus.Util.Pred.tests
    , Test.Consensus.Util.NonEmptyBitmap.tests
    , Test.Consensus.Util.SparseBitmap.tests
    , testGroup
        "HardFork"
        [ testGroup
            "History"
            [ Test.Consensus.HardFork.Summary.tests
            , Test.Consensus.HardFork.History.tests
            ]
        , testGroup
            "Combinator"
            [ Test.Consensus.HardFork.Forecast.tests
            ]
        ]
    , Test.Consensus.Ledger.Tables.Diff.tests
    , Test.Consensus.Util.TimeBoundedLoop.tests
    ]
