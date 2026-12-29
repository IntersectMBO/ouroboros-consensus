{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

module Test.Ouroboros.Storage.PerasCertDB.Model
  ( Model (..)
  , initModel
  , openDB
  , closeDB
  , addCert
  , getWeightSnapshot
  , getLatestCertSeen
  , garbageCollect
  , hasRoundNo
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.TreeDiff (ToExpr (..), defaultExprViaShow)
import GHC.Generics (Generic)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (WithArrivalTime (..))
import Ouroboros.Consensus.Peras.Weight
  ( PerasWeightSnapshot
  , mkPerasWeightSnapshot
  )
import Ouroboros.Consensus.Storage.PerasCertDB.API
  ( AddPerasCertResult (..)
  )

data Model blk = Model
  { certs :: Set (WithArrivalTime (ValidatedPerasCert blk))
  , latestCertSeen :: Maybe (WithArrivalTime (ValidatedPerasCert blk))
  , persisted :: Map PerasRoundNo (WithArrivalTime (ValidatedPerasCert blk))
  -- ^ The certificates stored on disk, which survive closing the database and
  -- are restored when opening it. Unaffected by garbage collection.
  , open :: Bool
  }
  deriving Generic

deriving instance Show (PerasCert blk) => Show (Model blk)

instance Show (PerasCert blk) => ToExpr (Model blk) where
  toExpr = defaultExprViaShow

initModel :: Model blk
initModel =
  Model
    { open = False
    , certs = Set.empty
    , latestCertSeen = Nothing
    , persisted = Map.empty
    }

-- | Open the database, restoring the in-memory state from the 'persisted'
-- certificates. Previously garbage-collected certificates are thus restored.
--
-- The implementation only restores the most recent @maxVolatileCertCount@
-- certificates, a bound that tests never reach.
openDB :: Ord (PerasCert blk) => Model blk -> Model blk
openDB model@Model{persisted} =
  model
    { open = True
    , certs = Set.fromList (Map.elems persisted)
    , latestCertSeen = snd <$> Map.lookupMax persisted
    }

-- | Close the database.
--
-- The in-memory state is kept as is: it cannot be queried while the database
-- is closed, and 'openDB' rebuilds it from the 'persisted' certificates.
-- Clearing it would make the ChainDB model forget the weight boosts while
-- closed, spuriously receding its (weight-based) immutable tip.
closeDB :: Model blk -> Model blk
closeDB model = model{open = False}

addCert ::
  ( Ord (PerasCert blk)
  , IsPerasCert (PerasCert blk) blk
  ) =>
  Model blk -> WithArrivalTime (ValidatedPerasCert blk) -> (AddPerasCertResult, Model blk)
addCert model@Model{certs, latestCertSeen, persisted} cert
  | certs `hasRoundNo` cert = (PerasCertAlreadyInDB, model)
  | otherwise =
      ( AddedPerasCertToDB
      , model
          { certs = certs'
          , latestCertSeen = latestCertSeen'
          , persisted = persisted'
          }
      )
 where
  certs' = Set.insert cert certs
  -- Re-adding the certificate of a garbage-collected round overwrites its file.
  persisted' = Map.insert (getPerasCertRound cert) cert persisted
  latestCertSeen' =
    case latestCertSeen of
      Nothing ->
        Just cert
      Just prev
        | getPerasCertRound cert
            > getPerasCertRound prev ->
            Just cert
        | otherwise ->
            Just prev

hasRoundNo ::
  IsPerasCert (PerasCert blk) blk =>
  Set (WithArrivalTime (ValidatedPerasCert blk)) ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  Bool
hasRoundNo certs cert =
  (getPerasCertRound cert) `Set.member` (Set.map getPerasCertRound certs)

getWeightSnapshot ::
  ( IsPerasCert (PerasCert blk) blk
  , StandardHash blk
  ) =>
  Model blk -> PerasWeightSnapshot blk
getWeightSnapshot Model{certs} =
  mkPerasWeightSnapshot
    [ (getPerasCertPoint cert, vpcCertBoost (forgetArrivalTime cert))
    | cert <- Set.toList certs
    ]

getLatestCertSeen ::
  Model blk ->
  Maybe (WithArrivalTime (ValidatedPerasCert blk))
getLatestCertSeen Model{latestCertSeen} =
  latestCertSeen

garbageCollect ::
  IsPerasCert (PerasCert blk) blk =>
  SlotNo -> Model blk -> Model blk
garbageCollect slotNo model@Model{certs} =
  model
    { certs = Set.filter keepCert certs
    }
 where
  keepCert cert = pointSlot (getPerasCertPoint cert) >= NotOrigin slotNo
