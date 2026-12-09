{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}

module Ouroboros.Consensus.Storage.PerasCertDB.API
  ( PerasCertDB (..)
  , AddPerasCertResult (..)
  , PerasRoundNo

    -- * Invariants
  , prop_addCertThenGetCertIds
  , prop_getCertsAfterZero
  , prop_getCertsAfterMonotonic
  , prop_addCertLatestCertSeenMonotonic
  ) where

import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import GHC.Generics (Generic)
import NoThunks.Class
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (WithArrivalTime (..))
import Ouroboros.Consensus.Peras.Weight (PerasWeightSnapshot)
import Ouroboros.Consensus.Util.MonadSTM.NormalForm (MonadSTM (..))
import Ouroboros.Consensus.Util.STM (WithFingerprint (..))

data PerasCertDB m blk = PerasCertDB
  { addCert ::
      WithArrivalTime (ValidatedPerasCert blk) ->
      STM m (m AddPerasCertResult)
  -- ^ Add a Peras certificate to the database. The STM transaction adds the
  -- certificate to the in-memory index, and the resulting 'm' action performs
  -- tracing and might perform side-effects in implementations with on-disk
  -- storage.
  -- The 'AddPerasCertResult' indicates whether the certificate was actually
  -- added, or if it was already present.
  --
  -- NOTE: Use the @join . atomically@ pattern to run both the transaction
  -- and the side-effects in sequence.
  , getCertIds ::
      STM m (Set PerasRoundNo)
  -- ^ Get the set of all cert IDs currently in the database.
  , getCertIdMember :: STM m (PerasRoundNo -> Bool)
  -- ^ Test membership against a snapshot without expanding historical ranges.
  , getCertsAfter ::
      PerasRoundNo ->
      Word64 ->
      STM m (Map PerasRoundNo (m (Maybe (WithArrivalTime (ValidatedPerasCert blk)))))
  -- ^ Get at most the given number of certs with a round strictly greater than
  -- the given one, in ascending order. The bound counts read actions, including
  -- actions that subsequently return 'Nothing'.
  -- Unlike 'getVotesAfter' in 'PerasVoteDB', the resulting map contains 'm' actions to
  -- retrieve the certificates, instead of the certificates directly. A read may
  -- return 'Nothing' if a file is unavailable or invalid. This is to
  -- allow implementation with on-disk storage to retrieve certificates from disk.
  , getWeightSnapshot :: STM m (WithFingerprint (PerasWeightSnapshot blk))
  -- ^ Return the Peras weights in order compare the current selection against
  -- potential candidate chains, namely the weights for blocks not older than
  -- the current immutable tip. It might contain weights for even older blocks
  -- if they have not yet been garbage-collected.
  --
  -- The 'Fingerprint' is updated every time a new certificate is added, but it
  -- stays the same when certificates are garbage-collected.
  , getLatestCertSeen ::
      STM m (Maybe (WithArrivalTime (ValidatedPerasCert blk)))
  -- ^ This field impacts voting directly because having seen a certificate is a
  -- precondition for voting in any round except for the very first one
  -- (at origin).
  , garbageCollect ::
      SlotNo ->
      STM m (m ())
  -- ^ Garbage-collect certificates whose target slot is strictly smaller
  -- than the given slot number.
  -- The STM transaction clears the relevant chain-selection state. Certificates
  -- not yet written to disk remain available in memory; the resulting 'm'
  -- action retries their writes, and later garbage collections retry failures.
  --
  -- NOTE: Use the `join . atomically` pattern to consume its output.
  }
  deriving NoThunks via OnlyCheckWhnfNamed "PerasCertDB" (PerasCertDB m blk)

data AddPerasCertResult
  = AddedPerasCertToDB
  | PerasCertAlreadyInDB
  deriving stock (Generic, Eq, Ord, Show)
  deriving anyclass NoThunks

-- * Invariants

-- (currently not enforced, see https://github.com/tweag/cardano-peras/issues/217)

-- | After adding a cert, its round number should be present in 'getCertIds'.
prop_addCertThenGetCertIds ::
  ( MonadSTM m
  , IsPerasCert (PerasCert blk) blk
  ) =>
  PerasCertDB m blk ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  m Bool
prop_addCertThenGetCertIds db cert =
  atomically $ do
    let certRound = getPerasCertRound cert
    _ <- addCert db cert
    certIds <- getCertIds db
    pure $
      certRound `elem` certIds

-- | With readable files and no concurrent changes, ticket 0 returns all
-- certificates with a strictly positive round number.
-- NOTE: this property is not purely STM.
prop_getCertsAfterZero ::
  ( MonadSTM m
  , IsPerasCert (PerasCert blk) blk
  ) =>
  PerasCertDB m blk ->
  m Bool
prop_getCertsAfterZero db = do
  (allCertActions, certIds) <- atomically $ do
    allCerts <- getCertsAfter db zeroPerasRoundNo maxBound
    certIds <- getCertIds db
    pure (allCerts, certIds)
  allCertValues <- catMaybes <$> sequence (Map.elems allCertActions)
  let allCertIds =
        Set.fromList $
          fmap
            (getPerasCertRound . forgetArrivalTime)
            allCertValues
  pure $
    allCertIds == Set.delete zeroPerasRoundNo certIds

-- | 'getCertsAfter' returns strictly increasing ticket numbers.
prop_getCertsAfterMonotonic ::
  MonadSTM m =>
  PerasCertDB m blk ->
  PerasRoundNo ->
  m Bool
prop_getCertsAfterMonotonic db roundNo =
  atomically $ do
    certs <- getCertsAfter db roundNo maxBound
    let tickets = Map.keys certs
    pure $
      tickets == List.sort tickets
        && all (> roundNo) tickets

-- | After adding a cert, the round number reported by 'getLatestCertSeen'
-- should be greater than or equal to its previous value.
prop_addCertLatestCertSeenMonotonic ::
  ( MonadSTM m
  , IsPerasCert (PerasCert blk) blk
  ) =>
  PerasCertDB m blk ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  m Bool
prop_addCertLatestCertSeenMonotonic db cert =
  atomically $ do
    prevLatest <- getLatestCertSeen db
    _ <- addCert db cert
    newLatest <- getLatestCertSeen db
    pure $ case (prevLatest, newLatest) of
      (_, Nothing) -> False -- after adding a cert, the latest cert seen should not go back to 'Nothing'
      (Nothing, Just _) -> True -- if there was no cert seen before, any new cert should be greater than or equal to it
      (Just prev, Just new) -> getPerasCertRound new >= getPerasCertRound prev
