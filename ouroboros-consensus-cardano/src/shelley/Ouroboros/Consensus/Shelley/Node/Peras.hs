{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Peras support for Shelley.
--
-- NOTE: this module exists solely because the orphan module
-- 'Ouroboros.Consensus.Shelley.Node.Serialisation' needs some of these
-- instances, but defining them there would be too confusing.
module Ouroboros.Consensus.Shelley.Node.Peras () where

import Cardano.Binary (serialize)
import Cardano.Ledger.Api
import Cardano.Ledger.BaseTypes (Nonce)
import qualified Cardano.Ledger.Dijkstra.Forecast as Dijkstra
import qualified Cardano.Ledger.Shelley.API as SL
import qualified Cardano.Ledger.Shelley.LedgerState as SL
import Cardano.Ledger.State (PoolDistr)
import Control.Monad (when)
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Measure as Measure
import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable)
import Lens.Micro ((^.))
import Ouroboros.Consensus.Block.SupportsPeras
  ( BlockSupportsPeras (..)
  , IsPerasError (..)
  , PerasEpochContext (..)
  , ValidatedPerasCert (..)
  , VoidPerasCert
  , VoidPerasCrypto
  , VoidPerasError
  , VoidPerasVote
  , VoidPerasVotingCommitteeScheme
  , defaultForgePerasCert
  , defaultForgePerasVoteIfEligible
  , defaultVerifyPerasCert
  , defaultVerifyPerasVote
  )
import Ouroboros.Consensus.Committee.Class (CryptoSupportsVotingCommittee (..))
import Ouroboros.Consensus.Config.SecurityParam (SecurityParam (..))
import Ouroboros.Consensus.HardFork.Combinator.AcrossEras (OneEraPerasCert)
import Ouroboros.Consensus.HardFork.History (EpochToPerasRoundInfo (..), forgetEraIndex)
import Ouroboros.Consensus.HeaderValidation
  ( HeaderState (..)
  , Ticked (..)
  )
import Ouroboros.Consensus.Ledger.Abstract (LedgerConfig)
import Ouroboros.Consensus.Ledger.SupportsMempool
  ( ByteSize32 (..)
  , HasSizeForBlockBodyInclusion (..)
  , IgnoringOverflow (..)
  , TxLimits (..)
  )
import qualified Ouroboros.Consensus.Peras.Cert.V1 as V1
import Ouroboros.Consensus.Peras.Context
  ( BoundedPerasEpochContext (..)
  , StateSupportsPerasEpochContext (..)
  )
import qualified Ouroboros.Consensus.Peras.Crypto.BLS as BLS
import qualified Ouroboros.Consensus.Peras.Error.V1 as V1
import Ouroboros.Consensus.Peras.Params
  ( PerasParams
  , dijkstraPerasMaxCertSize
  , mkPerasParams
  , perasTargetCommitteeSize
  )
import Ouroboros.Consensus.Peras.Protocol (PerasProtocol (..))
import qualified Ouroboros.Consensus.Peras.Vote.V1 as V1
import qualified Ouroboros.Consensus.Peras.Voting.V1 as V1
import Ouroboros.Consensus.Protocol.PolyPraos
  ( PolyPraosState (praosStateEpochNonce)
  )
import qualified Ouroboros.Consensus.Protocol.PolyPraos as PolyPraos
import Ouroboros.Consensus.Protocol.Praos (ConsensusConfig (praosParams))
import qualified Ouroboros.Consensus.Protocol.Praos.Views as Praos
import Ouroboros.Consensus.Protocol.Praos2
  ( ConsensusConfig (leiosPraosConfig)
  , LeiosCrypto
  , Praos2
  )
import Ouroboros.Consensus.Shelley.Ledger.Block (ShelleyBlock (..))
import Ouroboros.Consensus.Shelley.Ledger.Ledger
  ( LedgerState (..)
  , Ticked (..)
  , shelleyLedgerGenesis
  )
import Ouroboros.Consensus.Shelley.Ledger.Mempool (AlonzoMeasure (..))

{-------------------------------------------------------------------------------
  StateSupportsPerasEpochContext
-------------------------------------------------------------------------------}

instance
  Typeable proto =>
  StateSupportsPerasEpochContext (ShelleyBlock proto ShelleyEra)
  where
  type
    MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock proto ShelleyEra) =
      EpochToPerasRoundInfo
  toMaybeEraIndexedEpochToPerasRoundInfo _ = forgetEraIndex
  fromMaybeEraIndexedEpochToPerasRoundInfo _ = id
  mkBoundedPerasEpochContextFromTickedState _ _ _ _ = Left "ShelleyEra does not support Peras"
  mkBoundedPerasEpochContextFromUntickedState _ _ _ _ = Left "ShelleyEra does not support Peras"
  mkPerasParamsFromLedger _ _ = Left "ShelleyEra does not support Peras"
  mkPerasParamsFromTickedLedger _ _ = Left "ShelleyEra does not support Peras"
  stabilisationWindow _ _ = 0

instance
  Typeable proto =>
  StateSupportsPerasEpochContext (ShelleyBlock proto AllegraEra)
  where
  type
    MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock proto AllegraEra) =
      EpochToPerasRoundInfo
  toMaybeEraIndexedEpochToPerasRoundInfo _ = forgetEraIndex
  fromMaybeEraIndexedEpochToPerasRoundInfo _ = id
  mkBoundedPerasEpochContextFromTickedState _ _ _ _ = Left "AllegraEra does not support Peras"
  mkBoundedPerasEpochContextFromUntickedState _ _ _ _ = Left "AllegraEra does not support Peras"
  mkPerasParamsFromLedger _ _ = Left "AllegraEra does not support Peras"
  mkPerasParamsFromTickedLedger _ _ = Left "AllegraEra does not support Peras"
  stabilisationWindow _ _ = 0

instance
  Typeable proto =>
  StateSupportsPerasEpochContext (ShelleyBlock proto MaryEra)
  where
  type
    MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock proto MaryEra) =
      EpochToPerasRoundInfo
  toMaybeEraIndexedEpochToPerasRoundInfo _ = forgetEraIndex
  fromMaybeEraIndexedEpochToPerasRoundInfo _ = id
  mkBoundedPerasEpochContextFromTickedState _ _ _ _ = Left "MaryEra does not support Peras"
  mkBoundedPerasEpochContextFromUntickedState _ _ _ _ = Left "MaryEra does not support Peras"
  mkPerasParamsFromLedger _ _ = Left "MaryEra does not support Peras"
  mkPerasParamsFromTickedLedger _ _ = Left "MaryEra does not support Peras"
  stabilisationWindow _ _ = 0

instance
  Typeable proto =>
  StateSupportsPerasEpochContext (ShelleyBlock proto AlonzoEra)
  where
  type
    MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock proto AlonzoEra) =
      EpochToPerasRoundInfo
  toMaybeEraIndexedEpochToPerasRoundInfo _ = forgetEraIndex
  fromMaybeEraIndexedEpochToPerasRoundInfo _ = id
  mkBoundedPerasEpochContextFromTickedState _ _ _ _ = Left "AlonzoEra does not support Peras"
  mkBoundedPerasEpochContextFromUntickedState _ _ _ _ = Left "AlonzoEra does not support Peras"
  mkPerasParamsFromLedger _ _ = Left "AlonzoEra does not support Peras"
  mkPerasParamsFromTickedLedger _ _ = Left "AlonzoEra does not support Peras"
  stabilisationWindow _ _ = 0

instance
  Typeable proto =>
  StateSupportsPerasEpochContext (ShelleyBlock proto BabbageEra)
  where
  type
    MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock proto BabbageEra) =
      EpochToPerasRoundInfo
  toMaybeEraIndexedEpochToPerasRoundInfo _ = forgetEraIndex
  fromMaybeEraIndexedEpochToPerasRoundInfo _ = id
  mkBoundedPerasEpochContextFromTickedState _ _ _ _ = Left "BabbageEra does not support Peras"
  mkBoundedPerasEpochContextFromUntickedState _ _ _ _ = Left "BabbageEra does not support Peras"
  mkPerasParamsFromLedger _ _ = Left "BabbageEra does not support Peras"
  mkPerasParamsFromTickedLedger _ _ = Left "BabbageEra does not support Peras"
  stabilisationWindow _ _ = 0

instance
  Typeable proto =>
  StateSupportsPerasEpochContext (ShelleyBlock proto ConwayEra)
  where
  type
    MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock proto ConwayEra) =
      EpochToPerasRoundInfo
  toMaybeEraIndexedEpochToPerasRoundInfo _ = forgetEraIndex
  fromMaybeEraIndexedEpochToPerasRoundInfo _ = id
  mkBoundedPerasEpochContextFromTickedState _ _ _ _ = Left "ConwayEra does not support Peras"
  mkBoundedPerasEpochContextFromUntickedState _ _ _ _ = Left "ConwayEra does not support Peras"
  mkPerasParamsFromLedger _ _ = Left "ConwayEra does not support Peras"
  mkPerasParamsFromTickedLedger _ _ = Left "ConwayEra does not support Peras"
  stabilisationWindow _ _ = 0

instance
  ( Typeable (Praos2 c)
  , LeiosCrypto c
  , Dijkstra.DijkstraEraForecast DijkstraEra
  , SL.EraForecast DijkstraEra
  ) =>
  StateSupportsPerasEpochContext (ShelleyBlock (Praos2 c) DijkstraEra)
  where
  type
    MaybeEraIndexedEpochToPerasRoundInfo (ShelleyBlock (Praos2 c) DijkstraEra) =
      EpochToPerasRoundInfo
  toMaybeEraIndexedEpochToPerasRoundInfo _ = forgetEraIndex
  fromMaybeEraIndexedEpochToPerasRoundInfo _ = id

  mkBoundedPerasEpochContextFromTickedState
    epochToPerasRoundInfo
    params
    TickedShelleyLedgerState{tickedShelleyLedgerState = newEpochStateDijkstra}
    TickedHeaderState{tickedHeaderStateChainDep} =
      mkBoundedPerasEpochContextDijkstra
        epochToPerasRoundInfo
        params
        (newEpochStateDijkstra ^. SL.nesStakePoolDistrG)
        ( praosStateEpochNonce
            (PolyPraos.tickedPraosStateChainDepState tickedHeaderStateChainDep)
        )

  mkBoundedPerasEpochContextFromUntickedState
    epochToPerasRoundInfo
    params
    ShelleyLedgerState{shelleyLedgerState = newEpochStateDijkstra}
    HeaderState{headerStateChainDep} =
      mkBoundedPerasEpochContextDijkstra
        epochToPerasRoundInfo
        params
        (newEpochStateDijkstra ^. SL.nesStakePoolDistrG)
        (praosStateEpochNonce headerStateChainDep)

  mkPerasParamsFromLedger cfg ShelleyLedgerState{shelleyLedgerState = newEpochStateDijkstra} =
    mkPerasParamsDijkstra cfg newEpochStateDijkstra

  mkPerasParamsFromTickedLedger cfg TickedShelleyLedgerState{tickedShelleyLedgerState = newEpochStateDijkstra} =
    mkPerasParamsDijkstra cfg newEpochStateDijkstra

  stabilisationWindow cfg _ =
    PolyPraos.praosRandomnessStabilisationWindow
      . praosParams
      . leiosPraosConfig
      $ cfg

-- | Common implementation of 'mkBoundedPerasEpochContextFromTickedState' and
-- 'mkBoundedPerasEpochContextFromUntickedState' for DijkstraEra, once the
-- stake distribution and epoch nonce have been extracted from the states.
mkBoundedPerasEpochContextDijkstra ::
  forall c.
  EpochToPerasRoundInfo ->
  PerasParams (ShelleyBlock (Praos2 c) DijkstraEra) ->
  PoolDistr ->
  Nonce ->
  Either String (BoundedPerasEpochContext (ShelleyBlock (Praos2 c) DijkstraEra))
mkBoundedPerasEpochContextDijkstra epochToRoundInfo params poolDistr epochNonce = first show $ do
  committeeInput <-
    V1.mkPerasVotingCommitteeInput @(ShelleyBlock (Praos2 c) DijkstraEra)
      poolDistr
      epochNonce
      (perasTargetCommitteeSize params)
  committee <-
    first injectVotingCommitteeError $
      mkVotingCommittee committeeInput
  pure
    BoundedPerasEpochContext
      { startPerasRoundNo = etpriEpochStartPerasRound epochToRoundInfo
      , endPerasRoundNo = etpriEpochEndPerasRound epochToRoundInfo
      , epochContext =
          PerasEpochContext
            { pecParams = params
            , pecCommittee = committee
            }
      }

-- | Common implementation of 'mkPerasParamsFromLedger' and
-- 'mkPerasParamsFromTickedLedger' for DijkstraEra.
mkPerasParamsDijkstra ::
  forall c.
  LeiosCrypto c =>
  LedgerConfig (ShelleyBlock (Praos2 c) DijkstraEra) ->
  SL.NewEpochState DijkstraEra ->
  Either String (PerasParams (ShelleyBlock (Praos2 c) DijkstraEra))
mkPerasParamsDijkstra cfg nes =
  case ( getPerasLedgerView (Proxy @(Praos2 c)) $
           Praos.forecastToPolyPraosLedgerView $
             SL.currentForecast nes
       ) of
    Nothing ->
      Left
        "Dijkstra protocol ledger view does not contain Peras parameters"
    Just perasLedgerView ->
      Right $
        mkPerasParams
          (SecurityParam (SL.sgSecurityParam (shelleyLedgerGenesis cfg)))
          (SL.sgActiveSlotCoeff (shelleyLedgerGenesis cfg))
          perasLedgerView

{-------------------------------------------------------------------------------
  HasSizeForBlockBodyInclusion
-------------------------------------------------------------------------------}

instance Typeable blk => HasSizeForBlockBodyInclusion (IgnoringOverflow ByteSize32) (V1.PerasCert blk) where
  getSizeForBlockBodyInclusion cert =
    IgnoringOverflow $ ByteSize32 $ fromIntegral $ LazyByteString.length $ serialize cert

instance
  HasSizeForBlockBodyInclusion (IgnoringOverflow ByteSize32) (V1.PerasCert blk) =>
  HasSizeForBlockBodyInclusion AlonzoMeasure (V1.PerasCert blk)
  where
  getSizeForBlockBodyInclusion = toAlonzo . getSizeForBlockBodyInclusion

instance
  HasSizeForBlockBodyInclusion (IgnoringOverflow ByteSize32) (OneEraPerasCert xs) =>
  HasSizeForBlockBodyInclusion AlonzoMeasure (OneEraPerasCert xs)
  where
  getSizeForBlockBodyInclusion = toAlonzo . getSizeForBlockBodyInclusion

toAlonzo :: (IgnoringOverflow ByteSize32) -> AlonzoMeasure
toAlonzo sz =
  AlonzoMeasure
    { byteSize = sz
    , exUnits = Measure.zero
    }

{-------------------------------------------------------------------------------
  BlockSupportsPeras
-------------------------------------------------------------------------------}

instance
  ( Typeable proto
  , TxLimits (ShelleyBlock proto ShelleyEra)
  ) =>
  BlockSupportsPeras (ShelleyBlock proto ShelleyEra)
  where
  type PerasVote (ShelleyBlock proto ShelleyEra) = VoidPerasVote (ShelleyBlock proto ShelleyEra)
  type PerasCert (ShelleyBlock proto ShelleyEra) = VoidPerasCert (ShelleyBlock proto ShelleyEra)
  type PerasError (ShelleyBlock proto ShelleyEra) = VoidPerasError (ShelleyBlock proto ShelleyEra)
  type PerasCrypto (ShelleyBlock proto ShelleyEra) = VoidPerasCrypto (ShelleyBlock proto ShelleyEra)
  type PerasVotingCommitteeScheme (ShelleyBlock proto ShelleyEra) = VoidPerasVotingCommitteeScheme
  forgePerasVoteIfEligible = defaultForgePerasVoteIfEligible
  verifyPerasVote = defaultVerifyPerasVote
  forgePerasCert = defaultForgePerasCert
  verifyPerasCert = defaultVerifyPerasCert
  getPerasCertInBlock _ = Right Nothing

instance
  ( Typeable proto
  , TxLimits (ShelleyBlock proto AllegraEra)
  ) =>
  BlockSupportsPeras (ShelleyBlock proto AllegraEra)
  where
  type PerasVote (ShelleyBlock proto AllegraEra) = VoidPerasVote (ShelleyBlock proto AllegraEra)
  type PerasCert (ShelleyBlock proto AllegraEra) = VoidPerasCert (ShelleyBlock proto AllegraEra)
  type PerasError (ShelleyBlock proto AllegraEra) = VoidPerasError (ShelleyBlock proto AllegraEra)
  type PerasCrypto (ShelleyBlock proto AllegraEra) = VoidPerasCrypto (ShelleyBlock proto AllegraEra)
  type PerasVotingCommitteeScheme (ShelleyBlock proto AllegraEra) = VoidPerasVotingCommitteeScheme
  forgePerasVoteIfEligible = defaultForgePerasVoteIfEligible
  verifyPerasVote = defaultVerifyPerasVote
  forgePerasCert = defaultForgePerasCert
  verifyPerasCert = defaultVerifyPerasCert
  getPerasCertInBlock _ = Right Nothing

instance
  ( Typeable proto
  , TxLimits (ShelleyBlock proto MaryEra)
  ) =>
  BlockSupportsPeras (ShelleyBlock proto MaryEra)
  where
  type PerasVote (ShelleyBlock proto MaryEra) = VoidPerasVote (ShelleyBlock proto MaryEra)
  type PerasCert (ShelleyBlock proto MaryEra) = VoidPerasCert (ShelleyBlock proto MaryEra)
  type PerasError (ShelleyBlock proto MaryEra) = VoidPerasError (ShelleyBlock proto MaryEra)
  type PerasCrypto (ShelleyBlock proto MaryEra) = VoidPerasCrypto (ShelleyBlock proto MaryEra)
  type PerasVotingCommitteeScheme (ShelleyBlock proto MaryEra) = VoidPerasVotingCommitteeScheme
  forgePerasVoteIfEligible = defaultForgePerasVoteIfEligible
  verifyPerasVote = defaultVerifyPerasVote
  forgePerasCert = defaultForgePerasCert
  verifyPerasCert = defaultVerifyPerasCert
  getPerasCertInBlock _ = Right Nothing

instance
  ( Typeable proto
  , TxLimits (ShelleyBlock proto AlonzoEra)
  ) =>
  BlockSupportsPeras (ShelleyBlock proto AlonzoEra)
  where
  type PerasVote (ShelleyBlock proto AlonzoEra) = VoidPerasVote (ShelleyBlock proto AlonzoEra)
  type PerasCert (ShelleyBlock proto AlonzoEra) = VoidPerasCert (ShelleyBlock proto AlonzoEra)
  type PerasError (ShelleyBlock proto AlonzoEra) = VoidPerasError (ShelleyBlock proto AlonzoEra)
  type PerasCrypto (ShelleyBlock proto AlonzoEra) = VoidPerasCrypto (ShelleyBlock proto AlonzoEra)
  type PerasVotingCommitteeScheme (ShelleyBlock proto AlonzoEra) = VoidPerasVotingCommitteeScheme
  forgePerasVoteIfEligible = defaultForgePerasVoteIfEligible
  verifyPerasVote = defaultVerifyPerasVote
  forgePerasCert = defaultForgePerasCert
  verifyPerasCert = defaultVerifyPerasCert
  getPerasCertInBlock _ = Right Nothing

instance
  ( Typeable proto
  , TxLimits (ShelleyBlock proto BabbageEra)
  ) =>
  BlockSupportsPeras (ShelleyBlock proto BabbageEra)
  where
  type PerasVote (ShelleyBlock proto BabbageEra) = VoidPerasVote (ShelleyBlock proto BabbageEra)
  type PerasCert (ShelleyBlock proto BabbageEra) = VoidPerasCert (ShelleyBlock proto BabbageEra)
  type PerasError (ShelleyBlock proto BabbageEra) = VoidPerasError (ShelleyBlock proto BabbageEra)
  type PerasCrypto (ShelleyBlock proto BabbageEra) = VoidPerasCrypto (ShelleyBlock proto BabbageEra)
  type PerasVotingCommitteeScheme (ShelleyBlock proto BabbageEra) = VoidPerasVotingCommitteeScheme
  forgePerasVoteIfEligible = defaultForgePerasVoteIfEligible
  verifyPerasVote = defaultVerifyPerasVote
  forgePerasCert = defaultForgePerasCert
  verifyPerasCert = defaultVerifyPerasCert
  getPerasCertInBlock _ = Right Nothing

instance
  ( Typeable proto
  , TxLimits (ShelleyBlock proto ConwayEra)
  ) =>
  BlockSupportsPeras (ShelleyBlock proto ConwayEra)
  where
  type PerasVote (ShelleyBlock proto ConwayEra) = VoidPerasVote (ShelleyBlock proto ConwayEra)
  type PerasCert (ShelleyBlock proto ConwayEra) = VoidPerasCert (ShelleyBlock proto ConwayEra)
  type PerasError (ShelleyBlock proto ConwayEra) = VoidPerasError (ShelleyBlock proto ConwayEra)
  type PerasCrypto (ShelleyBlock proto ConwayEra) = VoidPerasCrypto (ShelleyBlock proto ConwayEra)
  type PerasVotingCommitteeScheme (ShelleyBlock proto ConwayEra) = VoidPerasVotingCommitteeScheme
  forgePerasVoteIfEligible = defaultForgePerasVoteIfEligible
  verifyPerasVote = defaultVerifyPerasVote
  forgePerasCert = defaultForgePerasCert
  verifyPerasCert = defaultVerifyPerasCert
  getPerasCertInBlock _ = Right Nothing

instance
  ( Typeable proto
  , TxLimits (ShelleyBlock proto DijkstraEra)
  ) =>
  BlockSupportsPeras (ShelleyBlock proto DijkstraEra)
  where
  type PerasVote (ShelleyBlock proto DijkstraEra) = V1.PerasVote (ShelleyBlock proto DijkstraEra)
  type PerasCert (ShelleyBlock proto DijkstraEra) = V1.PerasCert (ShelleyBlock proto DijkstraEra)
  type PerasError (ShelleyBlock proto DijkstraEra) = V1.PerasError (ShelleyBlock proto DijkstraEra)
  type PerasCrypto (ShelleyBlock proto DijkstraEra) = BLS.PerasBLSCrypto
  type PerasVotingCommitteeScheme (ShelleyBlock proto DijkstraEra) = V1.PerasVotingCommitteeScheme
  forgePerasVoteIfEligible = defaultForgePerasVoteIfEligible
  verifyPerasVote = defaultVerifyPerasVote
  forgePerasCert ctx votes = do
    cert <- defaultForgePerasCert ctx votes
    let sizeUpperBound = V1.perasCertSizeUpperBound $ vpcCert cert
    when (sizeUpperBound > dijkstraPerasMaxCertSize) $
      Left $
        V1.PerasCertTooLargeError sizeUpperBound dijkstraPerasMaxCertSize
    pure cert
  verifyPerasCert = defaultVerifyPerasCert
  getPerasCertInBlock _ = Right Nothing
