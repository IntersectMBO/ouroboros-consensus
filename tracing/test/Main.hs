module Main (main) where

import qualified Test.Consensus.Tracing.ChainDB as ChainDB
import qualified Test.Consensus.Tracing.Dijkstra as Dijkstra
import qualified Test.Consensus.Tracing.Golden as Golden
import qualified Test.Consensus.Tracing.MetaTrace as MetaTrace
import Test.Tasty

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "tracing"
    [ ChainDB.tests
    , MetaTrace.tests
    , Golden.tests
    , Dijkstra.tests
    ]
