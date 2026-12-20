{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE TypeApplications #-}

-- | What one announcement can carry at most, read from a ledger view: the
-- block body, plus an endorser block and its closure where the protocol has
-- Leios, each at its maximum. Diffusion sizes its egress credit buckets by it.
module Test.Consensus.Cardano.FreshMax (tests) where

import Cardano.Ledger.BaseTypes
  ( Milliseconds32 (..)
  , Nonce (NeutralNonce)
  , ProtVer (..)
  , StrictMaybe (..)
  , boundRational
  )
import Cardano.Ledger.Chain (ChainChecksPParams (..))
import Cardano.Ledger.Coin (knownNonZeroCoin)
import Cardano.Ledger.Keys (GenDelegs (..))
import Cardano.Ledger.State (PoolDistr (..), emptyLeiosCommittee)
import Cardano.Protocol.Crypto (StandardCrypto)
import qualified Cardano.Protocol.TPraos.API as TPraos
import Cardano.Slotting.Slot (SlotInterval (..))
import qualified Data.Bimap as Bimap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.SOP.BasicFunctors (K (..))
import Data.SOP.Telescope (Telescope (..))
import Data.Word (Word32)
import Ouroboros.Consensus.Block (BlockProtocol)
import Ouroboros.Consensus.Byron.Ledger ()
import Ouroboros.Consensus.Cardano.Block (CardanoBlock)
import Ouroboros.Consensus.Cardano.CanHardFork ()
import Ouroboros.Consensus.HardFork.Combinator.Protocol.LedgerView (HardForkLedgerView_ (..))
import Ouroboros.Consensus.HardFork.Combinator.State.Types
  ( Current (..)
  , HardForkState (..)
  , Past (..)
  , TransitionInfo (..)
  )
import Ouroboros.Consensus.HardFork.History.Summary (initBound)
import Ouroboros.Consensus.Leios.FreshBytes (freshMaxBytesFromView, maxBlockBodyBytes)
import Ouroboros.Consensus.Leios.Protocol (LeiosLedgerView (..))
import Ouroboros.Consensus.Peras.Protocol (PerasLedgerView (..))
import Ouroboros.Consensus.Protocol.PBFT (PBftLedgerView (..))
import Ouroboros.Consensus.Protocol.Praos (LeiosOnly (..), PerasOnly (..), Praos)
import qualified Ouroboros.Consensus.Protocol.Praos.Views as Views
import Ouroboros.Consensus.Protocol.Praos2 (LeiosOnly (..), PerasOnly (..), Praos2)
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Ouroboros.Consensus.TypeFamilyWrappers (WrapLedgerView (..))
import Test.Tasty
import Test.Tasty.QuickCheck

tests :: TestTree
tests =
  testGroup
    "FreshMax"
    [ testProperty "with Leios: block body, endorser block and closure at their maxima" prop_leios
    , testProperty "without Leios: the block body alone" prop_praos
    , testProperty "the Cardano hard fork answers by the current era's view" prop_cardanoEra
    ]

-- | The block body maximum a view carries, and the two endorser-block maxima,
-- in any combination.
data Maxima = Maxima Word32 Word32 Word32
  deriving Show

instance Arbitrary Maxima where
  arbitrary = Maxima <$> size <*> size <*> size
   where
    size = frequency [(1, pure 0), (3, choose (1, 100_000)), (2, choose (100_000, 20_000_000))]
  shrink (Maxima b e t) =
    [Maxima b' e t | b' <- shrink b]
      ++ [Maxima b e' t | e' <- shrink e]
      ++ [Maxima b e t' | t' <- shrink t]

prop_leios :: Maxima -> Property
prop_leios (Maxima body ebBody ebTxs) =
  toInteger (freshMaxBytesFromView (Proxy @(Praos2 StandardCrypto)) (praos2View body ebBody ebTxs))
    === toInteger body + toInteger ebBody + toInteger ebTxs

-- | A protocol without Leios has nothing in the endorser-block fields, so the
-- maxima generated for them cannot reach the answer.
prop_praos :: Maxima -> Property
prop_praos (Maxima body _ _) =
  toInteger (freshMaxBytesFromView (Proxy @(Praos StandardCrypto)) (praosView body))
    === toInteger body

-- | The era a Cardano ledger view is in, with the maxima its view carries.
data EraView
  = -- | Byron's view carries no body maximum.
    AtByron
  | AtShelley Word32
  | AtConway Word32
  | AtDijkstra Maxima
  deriving Show

instance Arbitrary EraView where
  arbitrary =
    oneof
      [ pure AtByron
      , AtShelley <$> arbitrarySize
      , AtConway <$> arbitrarySize
      , AtDijkstra <$> arbitrary
      ]
   where
    arbitrarySize = (\(Maxima b _ _) -> b) <$> arbitrary
  shrink = \case
    AtByron -> []
    AtShelley b -> AtByron : map AtShelley (shrink b)
    AtConway b -> AtShelley b : map AtConway (shrink b)
    AtDijkstra m@(Maxima b _ _) -> AtConway b : map AtDijkstra (shrink m)

-- | The oracle: the era's body maximum, the fallback where the era's view has
-- none, and the endorser-block terms in the era with Leios.
prop_cardanoEra :: EraView -> Property
prop_cardanoEra era =
  toInteger (freshMaxBytesFromView (Proxy @(BlockProtocol (CardanoBlock StandardCrypto))) view)
    === expected
 where
  past = K (Past initBound initBound)
  current :: f blk -> Current f blk
  current = Current initBound
  hf = HardForkLedgerView TransitionImpossible . HardForkState
  (view, expected) = case era of
    AtByron ->
      ( hf $ TZ (current (WrapLedgerView (PBftLedgerView Bimap.empty)))
      , toInteger maxBlockBodyBytes
      )
    AtShelley b ->
      ( hf $ TS past $ TZ (current (WrapLedgerView (tpraosView b)))
      , toInteger b
      )
    AtConway b ->
      ( hf $
          TS past $
            TS past $
              TS past $
                TS past $
                  TS past $
                    TS past $
                      TZ (current (WrapLedgerView (praosView b)))
      , toInteger b
      )
    AtDijkstra (Maxima b e t) ->
      ( hf $
          TS past $
            TS past $
              TS past $
                TS past $
                  TS past $
                    TS past $
                      TS past $
                        TZ (current (WrapLedgerView (praos2View b e t)))
      , toInteger b + toInteger e + toInteger t
      )

tpraosView :: Word32 -> TPraos.TPraosLedgerView
tpraosView body =
  TPraos.TPraosLedgerView
    { TPraos.tplvD = fromMaybe (error "impossible") (boundRational 1)
    , TPraos.tplvExtraEntropy = NeutralNonce
    , TPraos.tplvPoolDistr = PoolDistr Map.empty (knownNonZeroCoin @1)
    , TPraos.tplvGenDelegs = GenDelegs Map.empty
    , TPraos.tplvChainChecks =
        ChainChecksPParams
          { ccMaxBHSize = 0
          , ccMaxBBSize = body
          , ccProtocolVersion = ProtVer minBound 0
          }
    }

praosView :: Word32 -> Views.PolyPraosLedgerView (Praos StandardCrypto)
praosView body =
  Views.PraosLedgerView
    { Views.plvPoolDistr = PoolDistr Map.empty (knownNonZeroCoin @1)
    , Views.plvMaxHeaderSize = 0
    , Views.plvMaxBodySize = body
    , Views.plvProtocolVersion = ProtVer minBound 0
    , Views.plvLeios = PraosLacksLeios ()
    , Views.plvPeras = PraosLacksPeras ()
    }

praos2View :: Word32 -> Word32 -> Word32 -> Views.PolyPraosLedgerView (Praos2 StandardCrypto)
praos2View body ebBody ebTxs =
  Views.PraosLedgerView
    { Views.plvPoolDistr = PoolDistr Map.empty (knownNonZeroCoin @1)
    , Views.plvMaxHeaderSize = 0
    , Views.plvMaxBodySize = body
    , Views.plvProtocolVersion = ProtVer minBound 0
    , Views.plvLeios =
        Praos2HasLeios
          MkLeiosLedgerView
            { llvCommittee = emptyLeiosCommittee
            , llvQuorumStakeThreshold = maxBound
            , llvAnnouncementPeriod = Milliseconds32 1000
            , llvVotePeriod = Milliseconds32 4000
            , llvDiffusionPeriod = Milliseconds32 7000
            , llvMaxEbBodySize = ebBody
            , llvMaxEbTxsSize = ebTxs
            , llvMaxTxSize = maxBound
            }
    , Views.plvPeras = Praos2HasPeras perasLedgerView
    }

perasLedgerView :: PerasLedgerView
perasLedgerView =
  MkPerasLedgerView
    { plvMinCandidateBlockAge = SlotInterval 90
    , plvHealingFactor = fromMaybe (error "impossible") (boundRational 1)
    , plvCertBoost = 15
    , plvTargetCommitteeSize = 900
    , plvBootstrapRound = SNothing
    , plvQuorumThresholdSafetyMargin = fromMaybe (error "impossible") (boundRational 0.02)
    }
