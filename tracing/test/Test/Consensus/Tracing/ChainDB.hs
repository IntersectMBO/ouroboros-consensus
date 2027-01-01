{-# LANGUAGE TypeFamilies #-}

module Test.Consensus.Tracing.ChainDB (tests) where

import Ouroboros.Consensus.Tracing.TipParent (tipParentHash)
import qualified Ouroboros.Network.AnchoredFragment as AF
import Ouroboros.Network.Block
  ( BlockNo (..)
  , ChainHash (..)
  , HeaderFields (..)
  , HeaderHash
  , SlotNo (..)
  , StandardHash
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

data Blk

type instance HeaderHash Blk = Int
instance StandardHash Blk

type Fragment = AF.AnchoredFragment (HeaderFields Blk)

tests :: TestTree
tests =
  testGroup
    "tipBlockParentHash"
    [ testCase "first block" $
        tipParentHash genesis base @?= GenesisHash
    , testCase "one-header append" $
        tipParentHash base left @?= BlockHash 10
    , testCase "same-slot fork switch" $
        tipParentHash left right @?= BlockHash 10
    , testCase "replacement on a non-genesis anchor" $
        tipParentHash (AF.anchorNewest 1 left) (AF.anchorNewest 1 right) @?= BlockHash 10
    , testCase "multi-header append" $
        tipParentHash base extended @?= BlockHash 21
    , testCase "switch to a longer fork" $
        tipParentHash left extended @?= BlockHash 21
    , testCase "empty fragment preserves fallback" $
        tipParentHash left genesis @?= BlockHash 20
    ]
 where
  genesis :: Fragment
  genesis = AF.Empty AF.AnchorGenesis
  base = genesis AF.:> HeaderFields (SlotNo 28) (BlockNo 1) 10
  left = base AF.:> HeaderFields (SlotNo 61) (BlockNo 2) 20
  right = base AF.:> HeaderFields (SlotNo 61) (BlockNo 2) 21
  extended = right AF.:> HeaderFields (SlotNo 89) (BlockNo 3) 30
