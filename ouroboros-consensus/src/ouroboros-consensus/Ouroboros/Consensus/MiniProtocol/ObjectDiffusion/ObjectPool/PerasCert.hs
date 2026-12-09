{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}

-- | Instantiate 'ObjectPoolReader' and 'ObjectPoolWriter' using Peras
-- certificates from the 'PerasCertDB' (or the 'ChainDB' which is wrapping the
-- 'PerasCertDB').
module Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.PerasCert
  ( makePerasCertPoolReaderFromChainDB
  , makePerasCertPoolWriterFromChainDB

    -- * For testing purposes
  , makeTestPerasCertPoolReaderFromCertDB
  , makeTestPerasCertPoolWriterFromCertDB
  ) where

import Data.Foldable (traverse_)
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import Ouroboros.Consensus.Block.SupportsPeras
  ( BlockSupportsPeras (..)
  , IsPerasCert (..)
  , PerasRoundNo
  , ValidatedPerasCert (..)
  , zeroPerasRoundNo
  )
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( SystemTime (..)
  , WithArrivalTime (..)
  )
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.API
  ( ObjectPoolReader (..)
  , ObjectPoolWriter (..)
  )
import Ouroboros.Consensus.Peras.Context
  ( PerasEpochContextResolverHandle
  , verifyPerasCertWithHandle
  )
import Ouroboros.Consensus.Storage.ChainDB.API (ChainDB)
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Storage.PerasCertDB.API
  ( PerasCertDB
  )
import qualified Ouroboros.Consensus.Storage.PerasCertDB.API as PerasCertDB
import Ouroboros.Consensus.Util.IOLike (IOLike, MonadSTM (..))

-------------------------------------------------------------------------------
-- Readers
-------------------------------------------------------------------------------

-- | Internal helper: create a pool reader from a @getCertsAfter@ function.
makePerasCertPoolReader ::
  ( IOLike m
  , IsPerasCert (PerasCert blk) blk
  ) =>
  ( PerasRoundNo ->
    Word64 ->
    STM m (Map PerasRoundNo (m (Maybe (WithArrivalTime (ValidatedPerasCert blk)))))
  ) ->
  ObjectPoolReader PerasRoundNo (PerasCert blk) PerasRoundNo m
makePerasCertPoolReader getCertsAfterSTM =
  ObjectPoolReader
    { oprObjectId = getPerasCertRound
    , oprZeroTicketNo = zeroPerasRoundNo
    , oprObjectsAfter = \lastKnown limit -> do
        batch <- getCertsAfterSTM lastKnown limit
        if Map.null batch
          then pure Nothing
          else pure . Just $ loadBatches limit Map.empty batch
    }
 where
  loadBatches remaining acc batch = do
    certs <- Map.traverseMaybeWithKey (\_ action -> fmap (vpcCert . forgetArrivalTime) <$> action) batch
    let remaining' = remaining - fromIntegral (Map.size certs)
        !acc' = Map.union acc certs
    case Map.lookupMax batch of
      Just (lastRound, _)
        | remaining' > 0 && fromIntegral (Map.size batch) == remaining -> do
            next <- atomically $ getCertsAfterSTM lastRound remaining'
            if Map.null next
              then pure acc'
              else loadBatches remaining' acc' next
      _ -> pure acc'

makeTestPerasCertPoolReaderFromCertDB ::
  ( IOLike m
  , IsPerasCert (PerasCert blk) blk
  ) =>
  PerasCertDB m blk ->
  ObjectPoolReader PerasRoundNo (PerasCert blk) PerasRoundNo m
makeTestPerasCertPoolReaderFromCertDB perasCertDB =
  makePerasCertPoolReader
    (PerasCertDB.getCertsAfter perasCertDB)

makePerasCertPoolReaderFromChainDB ::
  ( IOLike m
  , IsPerasCert (PerasCert blk) blk
  ) =>
  ChainDB m blk ->
  ObjectPoolReader PerasRoundNo (PerasCert blk) PerasRoundNo m
makePerasCertPoolReaderFromChainDB chainDB =
  makePerasCertPoolReader
    (ChainDB.getPerasCertsAfter chainDB)

-------------------------------------------------------------------------------
-- Writers
-------------------------------------------------------------------------------

-- | Create a pool writer directly from a 'PerasCertDB'. This is mostly meant
-- for tests against the 'PerasCertDB' in isolation; for actual production use,
-- see 'makePerasCertPoolWriterFromChainDB' which creates a pool writer from the
-- 'ChainDB' with proper handling of chain selection side-effects.
makeTestPerasCertPoolWriterFromCertDB ::
  ( IOLike m
  , BlockSupportsPeras blk
  ) =>
  SystemTime m ->
  PerasCertDB m blk ->
  PerasEpochContextResolverHandle m blk ->
  ObjectPoolWriter PerasRoundNo (PerasCert blk) m
makeTestPerasCertPoolWriterFromCertDB systemTime perasCertDB resolverHandle =
  ObjectPoolWriter
    { opwObjectId = getPerasCertRound
    , opwAddObjects = \certs -> do
        now <- systemTimeCurrent systemTime
        atomically $ do
          alreadyInDb <- PerasCertDB.getCertIds perasCertDB
          let certsNotAlreadyInDb = filter ((`Set.notMember` alreadyInDb) . getPerasCertRound) certs
          validatedCerts <- traverse (verifyPerasCertWithHandle resolverHandle) certsNotAlreadyInDb
          -- Some certs are invalid => reject the whole batch
          --
          -- NOTE: we could combine the two 'traverse' operations into one in
          -- which case any validated cert would be immediately added no matter
          -- what is the validity of the other certs in the batch.
          traverse_ (PerasCertDB.addCert perasCertDB . WithArrivalTime now) validatedCerts
    , opwHasObject = do
        certIds <- PerasCertDB.getCertIds perasCertDB
        pure $ \roundNo -> Set.member roundNo certIds
    }

-- | Create a pool writer from the 'ChainDB'. This properly handles any needed
-- chain selection side-effects.
makePerasCertPoolWriterFromChainDB ::
  ( IOLike m
  , BlockSupportsPeras blk
  ) =>
  SystemTime m ->
  ChainDB m blk ->
  ObjectPoolWriter PerasRoundNo (PerasCert blk) m
makePerasCertPoolWriterFromChainDB systemTime chainDB =
  let resolverHandle = ChainDB.getPerasEpochContextResolverHandle chainDB
   in ObjectPoolWriter
        { opwObjectId = getPerasCertRound
        , opwAddObjects = \certs -> do
            now <- systemTimeCurrent systemTime
            validatedCerts <- atomically $ do
              alreadyInDb <- ChainDB.getPerasCertIds chainDB
              let certsNotAlreadyInDb = filter ((`Set.notMember` alreadyInDb) . getPerasCertRound) certs
              traverse (verifyPerasCertWithHandle resolverHandle) certsNotAlreadyInDb
            -- Some certs are invalid => reject the whole batch
            --
            -- NOTE: we could combine the two 'traverse' operations into one in
            -- which case any validated cert would be immediately added no
            -- matter what is the validity of the other certs in the batch.
            traverse_ (ChainDB.addPerasCertAsync chainDB . WithArrivalTime now) validatedCerts
        , opwHasObject = do
            certIds <- ChainDB.getPerasCertIds chainDB
            pure $ \roundNo -> Set.member roundNo certIds
        }
