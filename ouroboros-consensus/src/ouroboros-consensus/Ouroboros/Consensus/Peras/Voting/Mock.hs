{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Ouroboros.Consensus.Peras.Voting.Mock
  ( mkMockPerasVotingCommitteeInput
  , mkMockBoundedPerasEpochContext
  ) where

import qualified Cardano.Crypto.Hash as Hash
import Cardano.Ledger.BaseTypes (Nonce (NeutralNonce))
import Cardano.Ledger.Coin (Coin (..), compactCoinOrError, knownNonZeroCoin)
import Cardano.Ledger.Keys (KeyHash (..), toVRFVerKeyHash)
import Cardano.Ledger.State (IndividualPoolStake (..), PoolDistr (..))
import Cardano.Prelude (maybeToEither)
import Data.Bifunctor (Bifunctor (..))
import qualified Data.ByteString.Char8 as BS8
import Data.List.NonEmpty (nonEmpty)
import qualified Data.Map as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Ouroboros.Consensus.Block.SupportsPeras
  ( BlockSupportsPeras (..)
  , IsPerasError (..)
  , PerasEpochContext (..)
  )
import Ouroboros.Consensus.Committee.Class (CryptoSupportsVotingCommittee (..))
import Ouroboros.Consensus.Committee.Types
  ( LedgerStake (..)
  , PoolId (..)
  , TargetCommitteeSize
  )
import Ouroboros.Consensus.HardFork.History.Qry (EpochToPerasRoundInfo (..))
import Ouroboros.Consensus.Peras.Context (BoundedPerasEpochContext (..))
import Ouroboros.Consensus.Peras.Crypto.Mock
  ( MockPerasCrypto
  , MockPerasVotingCommitteeScheme
  , VotingCommitteeInput (..)
  )
import Ouroboros.Consensus.Peras.Error.Mock (MockPerasError (..))
import Ouroboros.Consensus.Peras.Params (PerasParams, perasTargetCommitteeSize)

mkMockPerasVotingCommitteeInput ::
  forall blk.
  PerasCrypto blk ~ MockPerasCrypto blk =>
  PoolDistr ->
  Nonce ->
  TargetCommitteeSize ->
  Either
    (MockPerasError blk)
    (VotingCommitteeInput (PerasCrypto blk) (MockPerasVotingCommitteeScheme blk))
mkMockPerasVotingCommitteeInput poolDistr _epochNonce _targetCommitteeSize = do
  MockPerasVotingCommitteeInput
    <$> maybeToEither InputStakeDistrIsEmpty stakeDistr
 where
  stakeDistr =
    nonEmpty
      . fmap (bimap PoolId (LedgerStake . individualPoolStake))
      . Map.toList
      . unPoolDistr
      $ poolDistr

-- | A single-pool distribution for test blocks using the mock voting committee.
--
-- NOTE: this contains a single pool with a stake of 1 to avoid division by zero
-- should this value ever be used in a test context.
dummyPoolDistr :: PoolDistr
dummyPoolDistr =
  PoolDistr
    { unPoolDistr = Map.singleton dummyPoolId dummyPoolStake
    , pdTotalActiveStake = knownNonZeroCoin @1
    }
 where
  dummyPoolId =
    KeyHash
      . Hash.castHash
      . Hash.hashWith id
      . BS8.pack
      $ "peras-mock-pool"
  dummyPoolVrf =
    toVRFVerKeyHash
      . Hash.castHash
      . Hash.hashWith id
      . BS8.pack
      $ "peras-mock-pool-vrf"
  dummyPoolStake =
    IndividualPoolStake
      { individualPoolStake = 1
      , individualTotalPoolStake = compactCoinOrError (Coin 1)
      , individualPoolStakeVrf = dummyPoolVrf
      , individualPoolStakeBls = SNothing
      }

-- | Build a 'BoundedPerasEpochContext' for test blocks using the mock voting
-- committee, built from 'dummyPoolDistr' and 'NeutralNonce'.
mkMockBoundedPerasEpochContext ::
  forall blk.
  ( PerasCrypto blk ~ MockPerasCrypto blk
  , PerasVotingCommitteeScheme blk ~ MockPerasVotingCommitteeScheme blk
  ) =>
  EpochToPerasRoundInfo ->
  PerasParams blk ->
  Either String (BoundedPerasEpochContext blk)
mkMockBoundedPerasEpochContext epochToRoundInfo params = first show $ do
  committeeInput <-
    mkMockPerasVotingCommitteeInput @blk
      dummyPoolDistr
      NeutralNonce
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
