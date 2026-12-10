{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The transactions of a Shelley-based block, as tests and tools see them.
module Test.Consensus.Shelley.BlockTxs
  ( GenBlockTx (ShelleyBlockTx)
  , EraBlockTxToMempoolTx (..)
  ) where

import Cardano.Ledger.Allegra (AllegraEra)
import Cardano.Ledger.Alonzo (AlonzoEra)
import qualified Cardano.Ledger.Api as L
import Cardano.Ledger.Babbage (BabbageEra)
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx, Tx, txSeqBlockBodyL)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Mary (MaryEra)
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx))
import Cardano.Ledger.Shelley (ShelleyEra)
import qualified Cardano.Ledger.Shelley.API as SL
import Data.Foldable (toList)
import Lens.Micro ((.~), (^.))
import Ouroboros.Consensus.Shelley.Eras (ShelleyBasedEra)
import Ouroboros.Consensus.Shelley.Ledger
  ( GenBlockTx (ShelleyBlockTx)
  , ShelleyBlock (..)
  , mkShelleyTx
  )
import Test.Util.BlockTxs (HasBlockTxs (..))

instance (ShelleyBasedEra era, EraBlockTxToMempoolTx era) => HasBlockTxs (ShelleyBlock proto era) where
  extractTxs =
    map ShelleyBlockTx
      . toList
      . (^. txSeqBlockBodyL)
      . SL.blockBody
      . shelleyBlockRaw

  blockTxToMempoolTx (ShelleyBlockTx tx) = mkShelleyTx (eraBlockTxToMempoolTx tx)

-- | Construct a fresh submission from a full transaction. The ledger does not
-- expose this conversion, so the internal constructor is confined here.
class EraBlockTxToMempoolTx era where
  eraBlockTxToMempoolTx :: Tx TopTx era -> MempoolTx era

-- | For eras whose block and submission transaction formats are identical.
defaultBlockTxToMempoolTx :: Tx TopTx era -> MempoolTx era
defaultBlockTxToMempoolTx = UnsafeMkMempoolTx

instance EraBlockTxToMempoolTx ShelleyEra where
  eraBlockTxToMempoolTx = defaultBlockTxToMempoolTx

instance EraBlockTxToMempoolTx AllegraEra where
  eraBlockTxToMempoolTx = defaultBlockTxToMempoolTx

instance EraBlockTxToMempoolTx MaryEra where
  eraBlockTxToMempoolTx = defaultBlockTxToMempoolTx

instance EraBlockTxToMempoolTx AlonzoEra where
  eraBlockTxToMempoolTx = defaultBlockTxToMempoolTx

instance EraBlockTxToMempoolTx BabbageEra where
  eraBlockTxToMempoolTx = defaultBlockTxToMempoolTx

instance EraBlockTxToMempoolTx ConwayEra where
  eraBlockTxToMempoolTx = defaultBlockTxToMempoolTx

-- | Set the phase-2 validity flag to 'L.Phase2Valid' to ensure the invariant of
-- @'MempoolTx' 'DijkstraEra'@.
instance EraBlockTxToMempoolTx DijkstraEra where
  eraBlockTxToMempoolTx = UnsafeMkMempoolTx . (L.isPhase2ValidTxL .~ L.Phase2Valid)
