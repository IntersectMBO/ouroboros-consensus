{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE StandaloneKindSignatures #-}

module Ouroboros.Consensus.Storage.ChainDB.Impl.Args
  ( ChainDbArgs (..)
  , ChainDbSpecificArgs (..)
  , RelativeMountPoint (..)
  , completeChainDbArgs
  , defaultArgs
  , enableLedgerEvents
  , ensureValidateAll
  , updateQueryBatchSize
  , updateSnapshotPolicyArgs
  , updateTracer
  ) where

import Control.ResourceRegistry (ResourceRegistry)
import Control.Tracer (Tracer, nullTracer, (>$<))
import Data.Function ((&))
import Data.Kind
import Data.Time.Clock (secondsToDiffTime)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsProtocol
import Ouroboros.Consensus.Leios.Acquisitions (LeiosAcquisition)
import Ouroboros.Consensus.Leios.Cert (LeiosClaim)
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement)
import Ouroboros.Consensus.Storage.ChainDB.API
  ( GetLoEFragment
  , LoE (LoEDisabled)
  )
import Ouroboros.Consensus.Storage.ChainDB.Impl.Leios (leiosBlockInfo)
import Ouroboros.Consensus.Storage.ChainDB.Impl.Types
  ( TraceEvent (..)
  )
import qualified Ouroboros.Consensus.Storage.ImmutableDB as ImmutableDB
import Ouroboros.Consensus.Storage.LedgerDB (LedgerDbBackendArgs)
import qualified Ouroboros.Consensus.Storage.LedgerDB as LedgerDB
import Ouroboros.Consensus.Storage.LedgerDB.Snapshots
import qualified Ouroboros.Consensus.Storage.LedgerDB.V2.Backend as LedgerDB
import qualified Ouroboros.Consensus.Storage.LedgerDB.V2.InMemory as InMemory
import Ouroboros.Consensus.Storage.LeiosDB.API (LeiosDbHandle)
import qualified Ouroboros.Consensus.Storage.PerasCertDB as PerasCertDB
import qualified Ouroboros.Consensus.Storage.PerasVoteDB as PerasVoteDB
import qualified Ouroboros.Consensus.Storage.VolatileDB as VolatileDB
import Ouroboros.Consensus.Util.Args
import Ouroboros.Consensus.Util.IOLike
import System.FS.API
import System.Random (StdGen)

{-------------------------------------------------------------------------------
  Arguments
-------------------------------------------------------------------------------}

data ChainDbArgs f m blk = ChainDbArgs
  { cdbImmDbArgs :: ImmutableDB.ImmutableDbArgs f m blk
  , cdbVolDbArgs :: VolatileDB.VolatileDbArgs f m blk
  , cdbLgrDbArgs :: LedgerDB.LedgerDbArgs f m blk
  , cdbPerasCertDbArgs :: PerasCertDB.PerasCertDbArgs f m blk
  , cdbPerasVoteDbArgs :: PerasVoteDB.PerasVoteDbArgs f m blk
  , cdbsArgs :: ChainDbSpecificArgs f m blk
  }

-- | Arguments specific to the ChainDB, not to the ImmutableDB, VolatileDB, or
-- LedgerDB.
type ChainDbSpecificArgs ::
  (Type -> Type) ->
  (Type -> Type) ->
  Type ->
  Type
data ChainDbSpecificArgs f m blk = ChainDbSpecificArgs
  { cdbsBlocksToAddSize :: Word
  -- ^ Size of the queue used to store asynchronously added blocks. This
  -- is the maximum number of blocks that could be kept in memory at the
  -- same time when the background thread processing the blocks can't keep
  -- up.
  , cdbsGcDelay :: DiffTime
  -- ^ Delay between copying a block to the ImmutableDB and triggering a
  -- garbage collection for the corresponding slot on the VolatileDB.
  --
  -- The goal of the delay is to ensure that the write to the ImmutableDB
  -- has been flushed to disk before deleting the block from the
  -- VolatileDB, so that a crash won't result in the loss of the block.
  , cdbsGcInterval :: DiffTime
  -- ^ Batch all scheduled GCs so that at most one GC happens every
  -- 'cdbsGcInterval'.
  , cdbsRegistry :: HKD f (ResourceRegistry m)
  , cdbsTracer :: Tracer m (TraceEvent blk)
  , cdbsHasFSGsmDB :: HKD f (SomeHasFS m)
  , cdbsTopLevelConfig :: HKD f (TopLevelConfig blk)
  , -- Limit on Eagerness
    cdbsLoE :: GetLoEFragment m blk
  -- ^ If this is 'LoEEnabled', it contains an action that returns the
  -- current LoE fragment.
  , cdbsSnapshotDelayRNG :: HKD f StdGen
  -- ^ RNG used to randomly determine the duration of snapshot delays
  , cdbsDelaySnapshots :: m Bool
  -- ^ Whether to wait out the randomised delay ('onDiskSnapshotDelayRange')
  -- before writing a requested snapshot, or to write it right away.
  --
  -- Asked every time a request is served. It may block, until the answer is
  -- known; the request is held, with the ledger state it pins, in the
  -- meantime.
  , cdbsLeiosDb :: HKD f (LeiosDbHandle m)
  -- ^ The node's LeiosDB. Whoever opened it closes it, not the ChainDB.
  , cdbsSubscribeLeiosAcquisitions :: HKD f (m (STM m LeiosAcquisition))
  -- ^ The next Leios acquisition; see
  -- 'Ouroboros.Consensus.NodeKernel.leiosAcquisitions'.
  , cdbsOnNewLeiosValidClaim :: HKD f (LeiosClaim -> LeiosAnnouncement -> STM m ())
  -- ^ Called with the claim of each new Leios certification ChainSel
  -- validates, and the announcement it certifies, in the transaction that
  -- establishes the claim.
  --
  -- It must be cheap and never block, since ChainSel runs it. As a callback
  -- instead of a new ChainDB query, it leaves to whoever opens the ChainDB how
  -- these are buffered, and for how many consumers: the ChainDB assumes nothing
  -- about what consumes them, and only minimally restricts the communication
  -- mechanism.
  }

-- | Default arguments
--
-- The following fields must still be defined:
--
-- * 'cdbsTracer'
-- * 'cdbsRegistry'
--
-- We a 'cdbsGcDelay' of 60 seconds and a 'cdbsGcInterval' of 10 seconds, this
-- means (see the properties in "Test.Ouroboros.Storage.ChainDB.GcSchedule"):
--
-- * The length of the 'GcSchedule' queue is @<= ⌈gcDelay / gcInterval⌉ + 1@,
--   i.e., @<= 7@.
-- * The overlap (number of blocks in both the VolatileDB and the ImmutableDB)
--   is the number of blocks synced in @gcDelay + gcInterval@ = 70s. E.g, when
--   bulk syncing at 1k-2k blocks/s, this means 70k-140k blocks. During normal
--   operation, we receive 1 block/20s (for Byron /and/ for Shelley), meaning
--   at most 4 blocks.
-- * The unnecessary overlap (the blocks that we haven't GC'ed yet but could
--   have, because of batching) < the number of blocks sync in @gcInterval@.
--   E.g., when syncing at 1k-2k blocks/s, this means 10k-20k blocks. During
--   normal operation, we receive 1 block/20s, meaning at most 1 block.
defaultSpecificArgs :: Monad m => Incomplete ChainDbSpecificArgs m blk
defaultSpecificArgs =
  ChainDbSpecificArgs
    { cdbsBlocksToAddSize = 10
    , cdbsGcDelay = secondsToDiffTime 60
    , cdbsGcInterval = secondsToDiffTime 10
    , cdbsRegistry = noDefault
    , cdbsTracer = nullTracer
    , cdbsHasFSGsmDB = noDefault
    , cdbsTopLevelConfig = noDefault
    , cdbsLoE = pure LoEDisabled
    , cdbsSnapshotDelayRNG = noDefault
    , cdbsDelaySnapshots = pure True
    , cdbsLeiosDb = noDefault
    , cdbsSubscribeLeiosAcquisitions = noDefault
    , cdbsOnNewLeiosValidClaim = noDefault
    }

-- | Default arguments
--
-- See 'ImmutableDB.defaultArgs', 'VolatileDB.defaultArgs', 'LgrDB.defaultArgs',
-- and 'defaultSpecificArgs' for a list of which fields are not given a default
-- and must therefore be set explicitly.
defaultArgs ::
  ( IOLike m
  , LedgerDB.LedgerDbSerialiseConstraints blk
  , LedgerSupportsProtocol blk
  , LedgerDB.CanUpgradeLedgerTables LedgerState blk
  ) =>
  Incomplete ChainDbArgs m blk
defaultArgs =
  ChainDbArgs
    ImmutableDB.defaultArgs
    VolatileDB.defaultArgs
    (LedgerDB.defaultArgs $ LedgerDB.SomeBackendArgs InMemory.InMemArgs)
    PerasCertDB.defaultArgs
    PerasVoteDB.defaultArgs
    defaultSpecificArgs

ensureValidateAll ::
  ChainDbArgs f m blk ->
  ChainDbArgs f m blk
ensureValidateAll args =
  args
    { cdbImmDbArgs =
        (cdbImmDbArgs args)
          { ImmutableDB.immValidationPolicy = ImmutableDB.ValidateAllChunks
          }
    , cdbVolDbArgs =
        (cdbVolDbArgs args)
          { VolatileDB.volValidationPolicy = VolatileDB.ValidateAll
          }
    }

completeChainDbArgs ::
  ( BlockSupportsProtocol blk
  , IOLike m
  ) =>
  ResourceRegistry m ->
  TopLevelConfig blk ->
  -- | Initial ledger
  ExtLedgerState blk ValuesMK ->
  ImmutableDB.ChunkInfo ->
  -- | Check integrity
  (blk -> Bool) ->
  -- | Immutable FS, see 'NodeDatabasePaths'
  (RelativeMountPoint -> SomeHasFS m) ->
  -- | Volatile  FS, see 'NodeDatabasePaths'
  (RelativeMountPoint -> SomeHasFS m) ->
  -- | Randomised snapshot delay RNG
  StdGen ->
  LedgerDbBackendArgs m blk ->
  -- | The node's LeiosDB
  LeiosDbHandle m ->
  -- | 'cdbsSubscribeLeiosAcquisitions'
  m (STM m LeiosAcquisition) ->
  -- | 'cdbsOnNewLeiosValidClaim'
  (LeiosClaim -> LeiosAnnouncement -> STM m ()) ->
  -- | A set of incomplete arguments, possibly modified wrt @defaultArgs@
  Incomplete ChainDbArgs m blk ->
  Complete ChainDbArgs m blk
completeChainDbArgs
  registry
  cdbsTopLevelConfig
  initLedger
  immChunkInfo
  checkIntegrity
  mkImmFS
  mkVolFS
  snapshotDelayRNG
  flavorArgs
  leiosDb
  subscribeLeiosAcquisitions
  onNewLeiosValidClaim
  defArgs =
    defArgs
      { cdbImmDbArgs =
          (cdbImmDbArgs defArgs)
            { ImmutableDB.immChunkInfo
            , ImmutableDB.immCheckIntegrity = checkIntegrity
            , ImmutableDB.immRegistry = registry
            , ImmutableDB.immCodecConfig = configCodec cdbsTopLevelConfig
            , ImmutableDB.immHasFS = mkImmFS $ RelativeMountPoint "immutable"
            }
      , cdbVolDbArgs =
          (cdbVolDbArgs defArgs)
            { VolatileDB.volHasFS = mkVolFS $ RelativeMountPoint "volatile"
            , VolatileDB.volCheckIntegrity = checkIntegrity
            , VolatileDB.volCodecConfig = configCodec cdbsTopLevelConfig
            , VolatileDB.volLeiosBlockInfo = leiosBlockInfo (configBlock cdbsTopLevelConfig)
            }
      , cdbLgrDbArgs =
          (cdbLgrDbArgs defArgs)
            { LedgerDB.lgrGenesis = pure initLedger
            , LedgerDB.lgrHasFS = mkVolFS $ RelativeMountPoint "ledger"
            , LedgerDB.lgrConfig =
                LedgerDB.configLedgerDb
                  cdbsTopLevelConfig
                  (LedgerDB.ledgerDbCfgComputeLedgerEvents $ LedgerDB.lgrConfig (cdbLgrDbArgs defArgs))
            , LedgerDB.lgrBackendArgs = flavorArgs
            }
      , cdbPerasCertDbArgs =
          (cdbPerasCertDbArgs defArgs)
            { PerasCertDB.pcdbaCodecConfig = configCodec cdbsTopLevelConfig
            , PerasCertDB.pcdbaHasFS = mkVolFS $ RelativeMountPoint "perascert"
            }
      , cdbPerasVoteDbArgs =
          PerasVoteDB.PerasVoteDbArgs
            { PerasVoteDB.pvdbaTracer = PerasVoteDB.pvdbaTracer (cdbPerasVoteDbArgs defArgs)
            }
      , cdbsArgs =
          (cdbsArgs defArgs)
            { cdbsRegistry = registry
            , cdbsTopLevelConfig
            , cdbsHasFSGsmDB = mkVolFS $ RelativeMountPoint "gsm"
            , cdbsSnapshotDelayRNG = snapshotDelayRNG
            , cdbsLeiosDb = leiosDb
            , cdbsSubscribeLeiosAcquisitions = subscribeLeiosAcquisitions
            , cdbsOnNewLeiosValidClaim = onNewLeiosValidClaim
            }
      }

updateTracer ::
  Monad m =>
  Tracer m (TraceEvent blk) ->
  ChainDbArgs f m blk ->
  ChainDbArgs f m blk
updateTracer trcr args =
  args
    { cdbImmDbArgs = (cdbImmDbArgs args){ImmutableDB.immTracer = TraceImmutableDBEvent >$< trcr}
    , cdbVolDbArgs = (cdbVolDbArgs args){VolatileDB.volTracer = TraceVolatileDBEvent >$< trcr}
    , cdbLgrDbArgs = (cdbLgrDbArgs args){LedgerDB.lgrTracer = TraceLedgerDBEvent >$< trcr}
    , cdbPerasCertDbArgs =
        (cdbPerasCertDbArgs args){PerasCertDB.pcdbaTracer = TracePerasCertDbEvent >$< trcr}
    , cdbPerasVoteDbArgs =
        (cdbPerasVoteDbArgs args){PerasVoteDB.pvdbaTracer = TracePerasVoteDbEvent >$< trcr}
    , cdbsArgs = (cdbsArgs args){cdbsTracer = trcr}
    }

updateSnapshotPolicyArgs ::
  SnapshotPolicyArgs ->
  ChainDbArgs f m blk ->
  ChainDbArgs f m blk
updateSnapshotPolicyArgs spa args =
  args{cdbLgrDbArgs = (cdbLgrDbArgs args){LedgerDB.lgrSnapshotPolicyArgs = spa}}

updateQueryBatchSize ::
  LedgerDB.QueryBatchSize ->
  ChainDbArgs f m blk ->
  ChainDbArgs f m blk
updateQueryBatchSize qbs args =
  args{cdbLgrDbArgs = (cdbLgrDbArgs args){LedgerDB.lgrQueryBatchSize = qbs}}

enableLedgerEvents ::
  Complete ChainDbArgs m blk ->
  Complete ChainDbArgs m blk
enableLedgerEvents args =
  args
    { cdbLgrDbArgs =
        (cdbLgrDbArgs args) & \x ->
          x
            { LedgerDB.lgrConfig =
                (LedgerDB.lgrConfig x){LedgerDB.ledgerDbCfgComputeLedgerEvents = ComputeLedgerEvents}
            }
    }

{-------------------------------------------------------------------------------
  Relative mount points
-------------------------------------------------------------------------------}

-- | A relative path for a 'MountPoint'
--
-- The root is determined by context.
newtype RelativeMountPoint = RelativeMountPoint FilePath
