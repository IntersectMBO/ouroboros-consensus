{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Implementation of the PerasCertDB.
--
-- The certificate database serves two purposes:
--
-- 1. Keep all recent certificates (i.e. whose boosted blocks are not older than
--    the immutable tip) in memory to allow fast computation of chain weight for
--    chain selection.
-- 2. Store all certificates a node has seen, validated and processed on disk,
--    so that they remain available to syncing nodes.
--
-- = Duty to remember
--
-- Certificates are only processed when they have a /chance/ to affect
-- chain selection, cf. 'Ouroboros.Consensus.Storage.ChainDB.Impl.ChainSel.chainSelSync'
-- and 'Ouroboros.Consensus.Storage.ChainDB.API.PerasCertIgnoredTooOld':
-- which amounts to checking the boosted block is volatile (i.e. not immutable).
-- This is so because diffusing of old certificates can be outright regarded as
-- adversarial behavior and, w.r.t. to the implementation, might already be outside
-- validation bounds. So a certificate must pass this /volatile check/
-- in order to reach the database.
-- Thus, a node's /duty to remember/ is to never forget a processed certificate.
--
-- For purposes of this implementation, a certificate is considered /historical/
-- after it has been garbage collected from the in-memory state.
-- Certificates are written to disk by 'implAddCert' return action, so that
-- storing happens eagerly (but not necessarily in a synchronous way, depending
-- on the caller). We do this to reduce the possibility of forgetting a
-- processed certificate to the minimum.
--
-- = Best-effort on-disk storage
--
-- Certificates are stored on disk so that they can be served to syncing
-- nodes, which is done on a best-effort basis. Neither the operation of a
-- caught-up node nor the correctness of the consensus protocol depend on this
-- storage.
--
-- Hence, errors concerning certificate files (e.g. a file that is corrupt or
-- cannot be read, written or removed) are never fatal. Instead, they
-- are traced, and the affected certificate is just not loaded from (or stored
-- on) disk.
--
-- = On-disk file format and versioning
--
-- Each certificate is stored in its own file, one per round. A file is a CBOR
-- sequence @version · rest@. Only the version is common to all formats: it
-- comes first so that readers can dispatch on it, and what follows is free to
-- change (e.g. the stored fields). Each version is expected to include a
-- checksum, so that corrupt files are cheaply detected when opening.
--
-- Files that cannot be loaded are kept when they might still be valid for
-- another node version or the failure might be transient (unreadable, unknown
-- version, undecodable payload), and removed when they are certainly corrupt
-- or misplaced (malformed, checksum or round mismatch). See
-- 'handleCertFileError'.
--
-- A newer node can read the files of older versions, as their integrity checks
-- and decoders are kept. An older node keeps files with an unknown version,
-- but it does not serve them (they are excluded from 'cfCheckedRoundNos'), and
-- overwrites them if it stores a certificate for the same round
-- ('writeCertFile' truncates the file).
module Ouroboros.Consensus.Storage.PerasCertDB.Impl
  ( -- * Opening
    PerasCertDbArgs (..)
  , PerasCertDbSerialiseConstraints
  , defaultArgs
  , createDB

    -- * Internal state (for tests)
  , PerasCertDbState (..)
  , invariantForPerasCertDbState

    -- * Trace types
  , TraceEvent (..)
  , CertFileError (..)
  , ReadFailureAction (..)
  , DiscardCertFileEvent (..)
  , StoreCertFileEvent (..)

    -- * Certificate serialisation (exported for testing)
  , CertFilePayload
  , CertFileVersion (..)
  , certFilePath
  , certFileVersionNumber
  , currentCertFileVersion
  , deserialiseCertFile
  , deserialiseCertPayload
  , frameCertFile
  , serialiseCertFile
  , certFileVersionFromNumber
  )
where

import Cardano.Binary
  ( Decoder
  , DecoderError (..)
  , Encoding
  , FromCBOR (..)
  , ToCBOR (..)
  , decodeFullDecoder
  , decodeListLenOf
  , encodeListLen
  , serialize
  )
import qualified Codec.CBOR.Read as CBOR
import Control.Monad (foldM, guard, unless, void, when)
import Control.Tracer (Tracer, nullTracer, traceWith)
import Data.Bifunctor
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isDigit)
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..), maybeToStrictMaybe, strictMaybeToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32, Word64, Word8)
import GHC.Generics (Generic, Generically (..))
import NoThunks.Class
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime (WithArrivalTime (..))
import Ouroboros.Consensus.Peras.Weight (PerasWeightSnapshot, mkPerasWeightSnapshot)
import Ouroboros.Consensus.Storage.PerasCertDB.API
import qualified Ouroboros.Consensus.Storage.PerasCertDB.RoundSet as RoundSet
import Ouroboros.Consensus.Storage.Serialisation (DecodeDisk (..), EncodeDisk (..))
import Ouroboros.Consensus.Util.Args
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.STM
import System.FS.API.Lazy
import System.FS.CRC (CRC (..), computeCRC)
import Text.Read (readMaybe)

{-------------------------------------------------------------------------------
  Database state
-------------------------------------------------------------------------------}

data PerasCertDbEnv m blk = PerasCertDbEnv
  { pcdbTracer :: !(Tracer m (TraceEvent blk))
  , pcdbState :: !(StrictTVar m (WithFingerprint (PerasCertDbState blk)))
  -- ^ The volatile state of the certificate database.
  , pcdbHasFS :: !(SomeHasFS m)
  , pcdbCodecConfig :: !(CodecConfig blk)
  , pcdbWriteLock :: !(StrictMVar m ())
  }
  deriving NoThunks via OnlyCheckWhnfNamed "PerasCertDbEnv" (PerasCertDbEnv m blk)

-- | INVARIANT: See 'invariantForPerasCertDbState'.
data PerasCertDbState blk = PerasCertDbState
  { pcdsCerts :: !(Map PerasRoundNo (WithArrivalTime (ValidatedPerasCert blk)))
  -- ^ The certificates by 'PerasRoundNo'.
  , pcdsPendingCerts :: !(Map PerasRoundNo (WithArrivalTime (ValidatedPerasCert blk)))
  -- ^ Evicted certificates whose writes have not yet succeeded.
  , pcdsHistoricalRounds :: !RoundSet.RoundSet
  -- ^ Rounds with certificate files, including certificates evicted from memory.
  , pcdsLatestCertSeen ::
      !(StrictMaybe (WithArrivalTime (ValidatedPerasCert blk)))
  -- ^ The certificate with the highest round number that has been added to the
  -- db since it has been opened, or restored from disk when opening it.
  }

deriving instance
  Show (PerasCert blk) =>
  Show (PerasCertDbState blk)

deriving instance
  NoThunks (PerasCert blk) =>
  NoThunks (PerasCertDbState blk)

deriving instance
  Generic (PerasCertDbState blk)

-- | Pending certificates have left the volatile cache and are not yet stored.
-- Volatile and historical rounds may overlap because writes are eager.
invariantForPerasCertDbState ::
  WithFingerprint (PerasCertDbState blk) -> Maybe String
invariantForPerasCertDbState st
  | not (Set.disjoint volatile pending) =
      Just "Volatile and pending certificate rounds overlap"
  | any (`RoundSet.member` historical) pending =
      Just "Pending and historical certificate rounds overlap"
  | otherwise = Nothing
 where
  PerasCertDbState{pcdsCerts, pcdsPendingCerts, pcdsHistoricalRounds = historical} = forgetFingerprint st
  volatile = Map.keysSet pcdsCerts
  pending = Map.keysSet pcdsPendingCerts

{-------------------------------------------------------------------------------
  Trace types
-------------------------------------------------------------------------------}

data TraceEvent blk
  = AddCert
      PerasRoundNo
      (WithArrivalTime (ValidatedPerasCert blk))
      AddPerasCertResult
  | GarbageCollected
      SlotNo
  | -- | A certificate file could not be loaded, see 'handleCertFileError'.
    DiscardCertFile
      DiscardCertFileEvent
  | -- | A certificate was (or failed to be) written to its file, see
    -- 'writeCertFile'.
    StoreCertFile
      StoreCertFileEvent

deriving instance
  Show (PerasCert blk) =>
  Show (TraceEvent blk)

deriving instance
  Eq (PerasCert blk) =>
  Eq (TraceEvent blk)

deriving instance
  Generic (TraceEvent blk)

{------------------------------------------------------------------------------
  Creating the database
------------------------------------------------------------------------------}

type PerasCertDbArgs :: (Type -> Type) -> (Type -> Type) -> Type -> Type
data PerasCertDbArgs f m blk = PerasCertDbArgs
  { pcdbaTracer :: Tracer m (TraceEvent blk)
  , pcdbaCodecConfig :: HKD f (CodecConfig blk)
  , pcdbaHasFS :: HKD f (SomeHasFS m)
  -- ^ Where certificates are persisted, so that they survive restarts.
  }

defaultArgs :: Monad m => Incomplete PerasCertDbArgs m blk
defaultArgs =
  PerasCertDbArgs
    { pcdbaTracer = nullTracer
    , pcdbaCodecConfig = noDefault
    , pcdbaHasFS = noDefault
    }

createDB ::
  forall m blk.
  ( IOLike m
  , BlockSupportsPeras blk
  , EncodeDisk blk (PerasCert blk)
  , DecodeDisk blk (PerasCert blk)
  ) =>
  Complete PerasCertDbArgs m blk ->
  m (PerasCertDB m blk)
createDB args = do
  pcds <- loadPerasCertDbState pcdbTracer pcdbCodecConfig pcdbHasFS
  pcdbState <-
    newTVarWithInvariantIO invariantForPerasCertDbState (WithFingerprint pcds (Fingerprint 0))
  pcdbWriteLock <- newMVar ()
  let env =
        PerasCertDbEnv
          { pcdbTracer
          , pcdbState
          , pcdbHasFS
          , pcdbCodecConfig
          , pcdbWriteLock
          }
  pure
    PerasCertDB
      { addCert = implAddCert env
      , getCertIds = implGetCertIds env
      , getCertIdMember = implGetCertIdMember env
      , getCertsAfter = implGetCertsAfter env
      , getWeightSnapshot = implGetWeightSnapshot env
      , getLatestCertSeen = implGetLatestCertSeen env
      , garbageCollect = implGarbageCollect env
      }
 where
  PerasCertDbArgs
    { pcdbaTracer = pcdbTracer
    , pcdbaCodecConfig = pcdbCodecConfig
    , pcdbaHasFS = pcdbHasFS
    } = args

type PerasCertDbSerialiseConstraints blk =
  ( EncodeDisk blk (PerasCert blk)
  , DecodeDisk blk (PerasCert blk)
  )

{-------------------------------------------------------------------------------
  API implementation
-------------------------------------------------------------------------------}

implAddCert ::
  ( IOLike m
  , IsPerasCert (PerasCert blk) blk
  , EncodeDisk blk (PerasCert blk)
  ) =>
  PerasCertDbEnv m blk ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  STM m (m AddPerasCertResult)
implAddCert env@PerasCertDbEnv{pcdbTracer, pcdbState} cert = do
  let roundNo = getPerasCertRound cert
  addPerasCertRes <- do
    WithFingerprint pcds fp <- readTVar pcdbState
    if Map.member roundNo (pcdsCerts pcds)
      || Map.member roundNo (pcdsPendingCerts pcds)
      || RoundSet.member roundNo (pcdsHistoricalRounds pcds)
      then pure PerasCertAlreadyInDB
      else do
        let pcdsCerts' = Map.insert roundNo cert (pcdsCerts pcds)
            pcdsLatestCertSeen' =
              case pcdsLatestCertSeen pcds of
                SNothing ->
                  SJust cert
                SJust prev
                  | getPerasCertRound cert
                      > getPerasCertRound prev ->
                      SJust cert
                  | otherwise ->
                      SJust prev
        writeTVar pcdbState $
          WithFingerprint
            PerasCertDbState
              { pcdsCerts = pcdsCerts'
              , pcdsPendingCerts = pcdsPendingCerts pcds
              , pcdsHistoricalRounds = pcdsHistoricalRounds pcds
              , pcdsLatestCertSeen = pcdsLatestCertSeen'
              }
            (succ fp)
        pure AddedPerasCertToDB
  pure $ do
    traceWith pcdbTracer (AddCert roundNo cert addPerasCertRes)
    when (addPerasCertRes == AddedPerasCertToDB) $
      writeCertFile env roundNo cert
    pure addPerasCertRes

implGetWeightSnapshot ::
  ( IOLike m
  , StandardHash blk
  , IsPerasCert (PerasCert blk) blk
  ) =>
  PerasCertDbEnv m blk ->
  STM m (WithFingerprint (PerasWeightSnapshot blk))
implGetWeightSnapshot PerasCertDbEnv{pcdbState} = do
  WithFingerprint pcds fp <- readTVar pcdbState
  let weights =
        {-# SCC "PerasCertDB.weightSnapshot" #-}
        mkPerasWeightSnapshot
          [ (getPerasCertPoint cert, vpcCertBoost (forgetArrivalTime cert))
          | cert <- Map.elems (pcdsCerts pcds)
          ]
  pure (WithFingerprint weights fp)

implGetCertIds ::
  IOLike m =>
  PerasCertDbEnv m blk ->
  STM m (Set PerasRoundNo)
implGetCertIds PerasCertDbEnv{pcdbState} = do
  PerasCertDbState{pcdsCerts, pcdsPendingCerts, pcdsHistoricalRounds} <-
    forgetFingerprint <$> readTVar pcdbState
  pure $
    Map.keysSet pcdsCerts
      `Set.union` Map.keysSet pcdsPendingCerts
      `Set.union` RoundSet.toSet pcdsHistoricalRounds

implGetCertIdMember :: IOLike m => PerasCertDbEnv m blk -> STM m (PerasRoundNo -> Bool)
implGetCertIdMember PerasCertDbEnv{pcdbState} = do
  PerasCertDbState{pcdsCerts, pcdsPendingCerts, pcdsHistoricalRounds} <-
    forgetFingerprint <$> readTVar pcdbState
  pure $ \r ->
    Map.member r pcdsCerts || Map.member r pcdsPendingCerts || RoundSet.member r pcdsHistoricalRounds

implGetCertsAfter ::
  (IOLike m, IsPerasCert (PerasCert blk) blk, DecodeDisk blk (PerasCert blk)) =>
  PerasCertDbEnv m blk ->
  PerasRoundNo ->
  Word64 ->
  STM m (Map PerasRoundNo (m (Maybe (WithArrivalTime (ValidatedPerasCert blk)))))
implGetCertsAfter PerasCertDbEnv{pcdbState, pcdbHasFS = someHasFS@(SomeHasFS hasFS), pcdbCodecConfig, pcdbTracer} roundNo limit = do
  PerasCertDbState{pcdsCerts, pcdsPendingCerts, pcdsHistoricalRounds} <-
    forgetFingerprint <$> readTVar pcdbState
  let bound = fromIntegral (min limit (fromIntegral (maxBound :: Int)))
      cached =
        fmap (pure . Just) $
          Map.take bound $
            Map.union
              (Map.take bound (snd $ Map.split roundNo pcdsCerts))
              (Map.take bound (snd $ Map.split roundNo pcdsPendingCerts))
      historicalRounds = RoundSet.takeAfter roundNo bound pcdsHistoricalRounds
      historical = Map.fromDistinctAscList [(r, loadCert r) | r <- historicalRounds, Map.notMember r cached]
      loadCert r = do
        fileResult <- readCertFilePayload hasFS r
        case fileResult >>= deserialiseCertPayload pcdbCodecConfig r of
          Left err -> handleCertFileError pcdbTracer someHasFS err >> pure Nothing
          Right cert
            | getPerasCertRound cert == r -> pure (Just cert)
            | otherwise ->
                handleCertFileError pcdbTracer someHasFS (CertFileRoundMismatch (getPerasCertRound cert) r)
                  >> pure Nothing
  pure $ Map.take bound $ Map.union cached historical

implGetLatestCertSeen ::
  IOLike m =>
  PerasCertDbEnv m blk ->
  STM m (Maybe (WithArrivalTime (ValidatedPerasCert blk)))
implGetLatestCertSeen PerasCertDbEnv{pcdbState} = do
  PerasCertDbState{pcdsLatestCertSeen} <-
    forgetFingerprint <$> readTVar pcdbState
  pure $ strictMaybeToMaybe pcdsLatestCertSeen

-- | Retain evicted certificates until their file has been written successfully.
implGarbageCollect ::
  forall m blk.
  ( IOLike m
  , IsPerasCert (PerasCert blk) blk
  , EncodeDisk blk (PerasCert blk)
  ) =>
  PerasCertDbEnv m blk ->
  SlotNo ->
  STM m (m ())
implGarbageCollect env@PerasCertDbEnv{pcdbTracer, pcdbState} slotNo = do
  -- No need to update the 'Fingerprint' as we only remove certificates that do
  -- not matter for comparing interesting chains.
  modifyTVar pcdbState (fmap gc)
  pending <- pcdsPendingCerts . forgetFingerprint <$> readTVar pcdbState
  pure $ do
    traceWith pcdbTracer (GarbageCollected slotNo)
    traverse_ (uncurry (writeCertFile env)) (Map.toAscList pending)
 where
  gc :: PerasCertDbState blk -> PerasCertDbState blk
  gc
    PerasCertDbState
      { pcdsCerts
      , pcdsPendingCerts
      , pcdsHistoricalRounds
      , pcdsLatestCertSeen
      } =
      let (pcdsCerts', evicted) =
            Map.partition
              (\cert -> pointSlot (getPerasCertPoint cert) >= NotOrigin slotNo)
              pcdsCerts
          notStored = Map.filterWithKey (\r _ -> not (RoundSet.member r pcdsHistoricalRounds)) evicted
       in PerasCertDbState
            { pcdsCerts = pcdsCerts'
            , pcdsPendingCerts = Map.union pcdsPendingCerts notStored
            , pcdsHistoricalRounds
            , pcdsLatestCertSeen = pcdsLatestCertSeen
            }

{-------------------------------------------------------------------------------
  On-disk storage: loading
-------------------------------------------------------------------------------}

-- | Initialise the 'PerasCertDbState' with the most recent
-- 'maxVolatileCertCount' certificates stored on disk.
--
-- Certificate files that cannot be loaded (e.g. corrupt after an interrupted
-- write) are skipped, and kept or removed depending on the
-- 'CertFileError' (see 'handleCertFileError'). As the most recent files are
-- selected before being deserialised, fewer than 'maxVolatileCertCount'
-- certificates may be loaded even if older ones are available.
-- Nevertheless this is fine because trying to load 'maxVolatileCertCount'
-- covers the maximum slot span of the volatile suffix, so older certificates
-- cannot be relevant to chain selection.
loadPerasCertDbState ::
  ( IOLike m
  , IsPerasCert (PerasCert blk) blk
  , DecodeDisk blk (PerasCert blk)
  ) =>
  Tracer m (TraceEvent blk) ->
  CodecConfig blk ->
  SomeHasFS m ->
  m (PerasCertDbState blk)
loadPerasCertDbState tracer ccfg someHasFS@(SomeHasFS hasFS) = do
  createDirectoryIfMissing hasFS True rootDir
  -- Each file is read and integrity checked exactly once. The strict
  -- accumulator ensures that at most 'maxVolatileCertCount' payloads are
  -- retained at any time.
  CertFiles
    { cfCheckedRoundNos = checkedRoundNos
    , cfRecentPayloads = RecentPayloads payloads
    } <-
    foldM (\ !acc name -> (acc <>) <$> certFile name) mempty
      =<< listDirectory hasFS rootDir
  -- Only the most recent certificates are deserialised. Failures are traced,
  -- and the corresponding certificates ignored.
  pcdsCerts <- Map.traverseMaybeWithKey deserialise payloads
  pure
    PerasCertDbState
      { pcdsCerts
      , pcdsPendingCerts = Map.empty
      , pcdsHistoricalRounds = checkedRoundNos
      , pcdsLatestCertSeen = maybeToStrictMaybe (snd <$> Map.lookupMax pcdsCerts)
      }
 where
  -- Certificates are discarded (i.e. not loaded into the state) from this pass
  -- as part of error handling. Note that in some cases discarded certificate
  -- files remain available for later reads from disk. See 'handleCertFileError'.
  handleErr = handleCertFileError tracer someHasFS
  deserialise roundNo payload = case deserialiseCertPayload ccfg roundNo payload of
    Left err -> Nothing <$ handleErr err
    Right cert
      | -- The CRC does not cover the file name, so check that
        -- the certificate is keyed by its own round.
        getPerasCertRound cert /= roundNo ->
          Nothing <$ handleErr (CertFileRoundMismatch (getPerasCertRound cert) roundNo)
      | otherwise -> pure (Just cert)

  -- The contribution of a single directory entry.
  certFile name = case certRoundFromFileName name of
    Nothing -> pure mempty
    Just roundNo ->
      readCertFilePayload hasFS roundNo >>= \case
        Left err -> mempty <$ handleErr err
        Right (CertFilePayload fileVersion payload) ->
          pure
            CertFiles
              { cfCheckedRoundNos = RoundSet.singleton roundNo
              , -- Copy, so that the retained payload does not pin the (larger)
                -- read buffer it was sliced from.
                cfRecentPayloads =
                  RecentPayloads $
                    Map.singleton roundNo (CertFilePayload fileVersion (BSL.copy payload))
              }

-- | Certificate files gathered when opening the database.
data CertFiles = CertFiles
  { cfCheckedRoundNos :: !RoundSet.RoundSet
  -- ^ The rounds of all the certificate files with a known format version that
  -- pass the integrity check. This is /not/ a set of rounds with valid
  -- certificates, as these files might still fail to deserialise or have a
  -- round mismatch (and thus be kept or removed), which is only checked for
  -- the most recent ones.
  , cfRecentPayloads :: !RecentPayloads
  -- ^ The payloads of the most recent ones.
  }
  deriving stock Generic
  deriving (Semigroup, Monoid) via Generically CertFiles

-- | The serialised payloads of the (at most) 'maxVolatileCertCount' most
-- recent rounds, along with the version of their format.
newtype RecentPayloads = RecentPayloads (Map PerasRoundNo CertFilePayload)
  deriving newtype Monoid

instance Semigroup RecentPayloads where
  RecentPayloads a <> RecentPayloads b =
    RecentPayloads $ Map.drop (Map.size (a <> b) - maxVolatileCertCount) (a <> b)

-- | The maximum number of certificates (one per round) within a common prefix
-- window of @3k/f@ slots, e.g. for a Peras round length of 90 slots, and default
-- parameters @k = 2160@ and @f = 1/20@, this equals 1440 certificates.
-- Used as a bound on the certificates loaded in memory when opening.
maxVolatileCertCount :: Int
maxVolatileCertCount = ceiling $ cqWindow / (toRational . unPerasRoundLength $ dijkstraPerasRoundLength)
 where
  k = 2160
  f = 1 / 20
  cqWindow = 3 * k / f

{-------------------------------------------------------------------------------
  On-disk storage: unreadable files
-------------------------------------------------------------------------------}

-- | Reason why a certificate file on disk could not be loaded into a
-- @WithArrivalTime (ValidatedPerasCert blk)@.
--
-- These are never thrown. Instead, they are traced, and the file is kept or
-- removed depending on the error (see 'handleCertFileError' and the
-- module documentation). Each constructor carries the round in the name of
-- the affected file for handling it.
data CertFileError
  = -- | The file could not be opened or read (e.g. it is missing). Any
    -- 'FsError' is reported this way, see 'readCertFilePayload'.
    CertFileReadError PerasRoundNo FsError
  | -- | The leading version or what the version requires to check the file
    -- (e.g. the CRC in version 1) could not be deserialised, or the version is
    -- the reserved @0@, i.e. the file is corrupt (e.g. truncated, zeroed or
    -- overwritten with garbage).
    CertFileMalformed PerasRoundNo DecoderError
  | -- | The version of the file format is unknown to this node, i.e. the file
    -- was most likely written by a newer node version (e.g. before a node
    -- downgrade). Nothing after the version is checked in this case.
    CertFileUnknownVersion PerasRoundNo Word8
  | -- | The file passed the integrity check and its version is known, but its
    -- payload could not be deserialised into a certificate. As the file is
    -- intact, this is most likely due to an incompatible change in the on-disk
    -- encoding of the certificate that came without a version bump (see
    -- 'CertFileVersion').
    CertFileUndecodable PerasRoundNo DecoderError
  | -- | The checksum stored in the file does not match its contents (which
    -- include the version), i.e. the file is corrupt (bit rot, a partial
    -- write, etc).
    CertFileChecksumMismatch PerasRoundNo
  | -- | The round of the certificate does not match the one in the file name,
    -- e.g. because the file was renamed externally. Carries the certificate's
    -- round and the file name's round, in that order.
    CertFileRoundMismatch PerasRoundNo PerasRoundNo
  deriving stock Show

-- | 'FsError' has no 'Eq' instance, so compare it with 'sameFsError'.
instance Eq CertFileError where
  CertFileReadError r e == CertFileReadError r' e' = r == r' && sameFsError e e'
  CertFileMalformed r e == CertFileMalformed r' e' = r == r' && e == e'
  CertFileUnknownVersion r v == CertFileUnknownVersion r' v' = r == r' && v == v'
  CertFileUndecodable r e == CertFileUndecodable r' e' = r == r' && e == e'
  CertFileChecksumMismatch r == CertFileChecksumMismatch r' = r == r'
  CertFileRoundMismatch c f == CertFileRoundMismatch c' f' = c == c' && f == f'
  _ == _ = False

-- | What is done with the file of a certificate that could not be loaded on
-- a 'DiscardCertFileEvent'. The affected rounds are those of the accompanying
-- 'CertFileError'.
-- While all stored certificates are must be _preserved_ for syncing nodes,
-- these actions make the on-disk storage of certificates not "immutable" nor
-- append-only, in constrast to the 'ImmutableDB'. This is because (1) node's are
-- allowed to have a partial view of the certificate history and aren't expected
-- to recover missing certificates, and (2) we don't keep corrupt certificates
-- to avoid repeated failures and only diffuse probably valid ones.
data ReadFailureAction
  = KeepCertFile
  | -- | 'CertFileErrors' that arise because a certificate cannot be recovered
    -- from its file, e.g. because the file has been tampered with, should
    -- trigger that file's removal from disk.
    RemoveCertFile
  deriving stock (Show, Eq)

-- | Events concerning a certificate file that could not be loaded.
data DiscardCertFileEvent
  = -- | The certificate file could not be loaded, and the given action is
    -- about to be performed on it.
    DiscardCert CertFileError ReadFailureAction
  | -- | The action of the preceding 'DiscardCert' failed (or could not be
    -- decided on, in which case that action is 'KeepCertFile').
    FailedReadFailureAction FsError
  deriving stock Show

-- | 'FsError' has no 'Eq' instance, so compare it with 'sameFsError'.
instance Eq DiscardCertFileEvent where
  DiscardCert e a == DiscardCert e' a' = e == e' && a == a'
  FailedReadFailureAction e == FailedReadFailureAction e' = sameFsError e e'
  _ == _ = False

-- | Decide what to do with the file of a certificate that could not be loaded,
-- trace it together with the 'CertFileError', and then do it.
--
-- The event is traced before acting on the file, so that the reason for the
-- action is recorded even if the action fails. Failures are traced too, but
-- are not fatal, as storing certificates on disk is best-effort (see the module
-- documentation).
handleCertFileError ::
  IOLike m => Tracer m (TraceEvent blk) -> SomeHasFS m -> CertFileError -> m ()
handleCertFileError tracer (SomeHasFS hasFS) e = case e of
  CertFileReadError _ _ -> traceAction KeepCertFile
  CertFileUndecodable _ _ -> traceAction KeepCertFile
  CertFileUnknownVersion _ _ -> traceAction KeepCertFile
  CertFileMalformed roundNo _ -> remove roundNo
  CertFileChecksumMismatch roundNo -> remove roundNo
  CertFileRoundMismatch _certRoundNo fileRoundNo -> remove fileRoundNo
 where
  traceAction = traceWith tracer . DiscardCertFile . DiscardCert e
  traceFailure = traceWith tracer . DiscardCertFile . FailedReadFailureAction

  remove roundNo = do
    traceAction RemoveCertFile
    nonFatally $ removeFile hasFS (certFilePath roundNo)

  -- Only 'FsError's (i.e. environmental file system failures) are tolerated:
  -- asynchronous exceptions must propagate, and any other exception is a bug.
  nonFatally io = try io >>= either traceFailure pure

{-------------------------------------------------------------------------------
  On-disk storage: file I/O
-------------------------------------------------------------------------------}

-- | Events concerning writing a certificate to its file.
data StoreCertFileEvent
  = -- | The certificate was written to its file.
    StoredCertFile PerasRoundNo
  | -- | The certificate could not be written to its file.
    FailedToStoreCertFile PerasRoundNo FsError
  deriving stock Show

-- | 'FsError' has no 'Eq' instance, so compare it with 'sameFsError'.
instance Eq StoreCertFileEvent where
  StoredCertFile r == StoredCertFile r' = r == r'
  FailedToStoreCertFile r e == FailedToStoreCertFile r' e' = r == r' && sameFsError e e'
  _ == _ = False

-- | Write a certificate with its arrival time to an independent file on disk.
--
-- The outcome is traced. Failures are not fatal, as storing certificates on
-- disk is best-effort (see the module documentation).
writeCertFile ::
  (IOLike m, EncodeDisk blk (PerasCert blk)) =>
  PerasCertDbEnv m blk ->
  PerasRoundNo ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  m ()
writeCertFile PerasCertDbEnv{pcdbTracer, pcdbState, pcdbWriteLock, pcdbHasFS = SomeHasFS hasFS, pcdbCodecConfig} roundNo cert =
  withMVar pcdbWriteLock $ \_ -> mask $ \restore -> do
    alreadyStored <-
      atomically $
        RoundSet.member roundNo . pcdsHistoricalRounds . forgetFingerprint <$> readTVar pcdbState
    unless alreadyStored $ do
      result <- try (restore write)
      case result of
        Right () -> do
          atomically $ modifyTVar pcdbState $ fmap $ \state ->
            state
              { pcdsHistoricalRounds = RoundSet.insert roundNo (pcdsHistoricalRounds state)
              , pcdsPendingCerts = Map.delete roundNo (pcdsPendingCerts state)
              }
          traceWith pcdbTracer (StoreCertFile (StoredCertFile roundNo))
        Left (err :: FsError) -> traceWith pcdbTracer (StoreCertFile (FailedToStoreCertFile roundNo err))
 where
  write = withFile hasFS (certFilePath roundNo) (AppendMode AllowExisting) $ \h -> do
    hTruncate hasFS h 0
    void $ hPutAll hasFS h $ serialiseCertFile pcdbCodecConfig currentCertFileVersion cert

-- | Read the certificate file corresponding to the given `PerasRoundNo` and
-- check its integrity, returning the (still serialised) certificate payload
-- along with the version of its format.
-- NOTE: The certificate is not deserialised here, as this operation runs on all
-- certificate files when creating the historical certificate index, so this
-- operation must remain cheap to compute.
--
-- NOTE: Every 'FsError' is caught and reported as a 'CertFileReadError', so
-- that a file that cannot be read never prevents the database from opening.
-- This deliberately includes errors that are not specific to the file (e.g.
-- 'FsTooManyOpenFiles' or 'FsDeviceFull'), unlike the ImmutableDB and
-- VolatileDB, which treat any 'FsError' as fatal. In that case, the affected
-- certificates are skipped (and the errors traced) rather than the node failing.
readCertFilePayload ::
  IOLike m =>
  HasFS m h ->
  PerasRoundNo ->
  m (Either CertFileError CertFilePayload)
readCertFilePayload hasFS roundNo = do
  readResult <- try $ withFile hasFS (certFilePath roundNo) ReadMode (hGetAll hasFS)
  pure $ case readResult of
    Left (err :: FsError) -> Left (CertFileReadError roundNo err)
    Right fileBytes -> certFileBytesIntegrityCheck roundNo fileBytes

{-------------------------------------------------------------------------------
  On-disk storage: file format
-------------------------------------------------------------------------------}

-- | The versions of the certificate file format known to this node, i.e. those
-- it can read. Files with any other version are reported as
-- 'CertFileUnknownVersion' (and kept).
--
-- The version is the only part of a file that is common to all versions of the
-- format: it comes first, and everything after it is defined by the version.
-- See the module documentation for the rationale.
--
-- /Any/ change to the bytes written by 'serialiseCertFile' requires a new
-- version. Otherwise, files written by other node versions would be removed
-- as corrupt or misinterpreted.
--
-- To add a version:
--
-- 1. Add a constructor, with its number in 'certFileVersionNumber' (flagged by
-- the compiler).
-- 2. Make it the 'currentCertFileVersion'.
-- 3. Add its framing and payload encoder, and its integrity check and payload
--    decoder, next to those of the other versions, and dispatch to them from
--    'frameCertFile', 'encodeCertPayload', 'certFileBytesIntegrityCheck' and
--    'deserialiseCertPayload' (the compiler flags all of them).
--
-- The integrity check and decoder of older versions /must/ be kept unchanged, so
-- that files written by older node versions can still be read. Likewise for
-- their framing and encoder, so that tests keep exercising those files.
--
-- Note that 'writeCertFile' only ever writes the 'currentCertFileVersion'.
-- 'serialiseCertFile' can serialise any version, which is meant for tests (e.g.
-- to check that older versions can still be read).
--
-- The compiler cannot detect a change to the encodings defined elsewhere that
-- comes without a new version, so the bytes written by 'serialiseCertFile' are
-- checked by a golden test, and the file is specified in
-- @ouroboros-consensus-cardano/cddl/disk/perascertdb/certFile.cddl@.
data CertFileVersion
  = -- | The file is the concatenation of three CBOR data items: the version,
    -- the CRC (of the version followed by the payload), and the payload, which
    -- is the CBOR list @[arrivalTime, boost, cert]@.
    --
    -- The CRC covers the version so that a corrupted version that lands on
    -- another known version is detected as a checksum mismatch (and the file
    -- removed), rather than kept as undecodable. It comes before the payload
    -- so that the payload is the unconsumed suffix when reading it.
    CertFileV1
  deriving stock (Show, Eq, Enum, Bounded)

-- | The version of the certificate file format written by this node.
currentCertFileVersion :: CertFileVersion
currentCertFileVersion = CertFileV1

-- | The number identifying a version of the certificate file format on disk.
--
-- It must be injective, and must never return the reserved @0@, so that a
-- zeroed file is detected as malformed (and removed) rather than as having an
-- unknown version (and kept). These invariants are not checked.
certFileVersionNumber :: CertFileVersion -> Word8
certFileVersionNumber = \case
  CertFileV1 -> 1

-- | Inverse of 'certFileVersionNumber', returning 'Nothing' for unknown
-- versions.
certFileVersionFromNumber :: Word8 -> Maybe CertFileVersion
certFileVersionFromNumber n =
  find ((== n) . certFileVersionNumber) [minBound .. maxBound]

-- | The (still serialised) payload of a certificate file, along with the
-- version of its format, which determines how to deserialise it.
data CertFilePayload = CertFilePayload !CertFileVersion !BSL.ByteString

-- | Serialise a certificate as the contents of its file, in the given
-- 'CertFileVersion' of the format. See 'CertFileVersion' for the rationale of
-- the format.
--
-- In practice, 'writeCertFile' always passes the 'currentCertFileVersion'; other
-- versions are meant for tests.
--
-- Any change to the bytes written here, or in the encodings it depends on,
-- requires a new 'CertFileVersion' that becomes the 'currentCertFileVersion'.
serialiseCertFile ::
  EncodeDisk blk (PerasCert blk) =>
  CodecConfig blk ->
  CertFileVersion ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  BSL.ByteString
serialiseCertFile ccfg version = frameCertFile version . serialiseCertPayload ccfg version

-- | Wrap the (serialised) payload of a certificate file in the given
-- 'CertFileVersion' of the format, i.e. add the leading version and whatever
-- that version requires for its integrity check.
--
-- The payload is not checked, so tests can use this to write intact files with
-- arbitrary payloads.
frameCertFile :: CertFileVersion -> BSL.ByteString -> BSL.ByteString
frameCertFile version payload =
  -- NOTE: The version must come first: readers dispatch on it before anything
  -- else.
  versionBytes <> case version of
    CertFileV1 -> frameCertFileV1 versionBytes payload
 where
  versionBytes = serialize $ certFileVersionNumber version

-- | Serialise the payload of a certificate file, according to the given
-- 'CertFileVersion' of the format.
serialiseCertPayload ::
  EncodeDisk blk (PerasCert blk) =>
  CodecConfig blk ->
  CertFileVersion ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  BSL.ByteString
serialiseCertPayload ccfg = \case
  CertFileV1 -> serialize . encodeCertPayloadV1 ccfg

-- | Deserialisation of a certificate file in a single pass, including integrity check.
-- Inverse of 'serialiseCertFile' (for any known version).
deserialiseCertFile ::
  DecodeDisk blk (PerasCert blk) =>
  CodecConfig blk ->
  PerasRoundNo ->
  BSL.ByteString ->
  Either CertFileError (WithArrivalTime (ValidatedPerasCert blk))
deserialiseCertFile ccfg roundNo fileBytes = do
  payload <- certFileBytesIntegrityCheck roundNo fileBytes
  cert <- deserialiseCertPayload ccfg roundNo payload
  pure cert

-- | Deserialise the (integrity checked) payload of a certificate file,
-- according to the version of its format.
deserialiseCertPayload ::
  DecodeDisk blk (PerasCert blk) =>
  CodecConfig blk ->
  PerasRoundNo ->
  CertFilePayload ->
  Either CertFileError (WithArrivalTime (ValidatedPerasCert blk))
deserialiseCertPayload ccfg roundNo (CertFilePayload fileVersion payload) =
  first (CertFileUndecodable roundNo) $
    decodeFullDecoder "PerasCertDB certificate file" decodePayload payload
 where
  decodePayload = case fileVersion of
    CertFileV1 -> decodeCertPayloadV1 ccfg

-- | Check the integrity of the contents of a certificate file, i.e. that its
-- leading version is known and that what follows it is intact according to
-- that version, and return the (still serialised) payload along with its
-- version.
--
-- The round identifies the file the bytes were read from, and is only used for
-- error reporting.
certFileBytesIntegrityCheck ::
  PerasRoundNo -> BSL.ByteString -> Either CertFileError CertFilePayload
certFileBytesIntegrityCheck roundNo fileBytes = do
  (afterVersion, fileVersionNumber) <- decodeLeading roundNo decodeVersionNumber fileBytes
  -- Everything after the version might differ in other versions, so files with
  -- an unknown version are not checked any further, not even for corruption of
  -- the version itself. They are kept.
  fileVersion <- case certFileVersionFromNumber fileVersionNumber of
    Just fileVersion -> Right fileVersion
    Nothing
      -- A zeroed file would otherwise be taken for an unknown version, and kept.
      | fileVersionNumber == 0 ->
          Left $
            CertFileMalformed roundNo $
              DecoderErrorCustom "PerasCertDB certificate file" "reserved version 0"
      | otherwise ->
          Left $ CertFileUnknownVersion roundNo fileVersionNumber
  let versionBytes = BSL.take (BSL.length fileBytes - BSL.length afterVersion) fileBytes
  case fileVersion of
    CertFileV1 -> checkCertFileV1 roundNo versionBytes afterVersion
 where
  decodeVersionNumber = fromCBOR

-- | Deserialise a leading CBOR data item, also returning the unconsumed suffix.
decodeLeading ::
  PerasRoundNo ->
  (forall s. Decoder s a) ->
  BSL.ByteString ->
  Either CertFileError (BSL.ByteString, a)
decodeLeading roundNo dec =
  first (CertFileMalformed roundNo . DecoderErrorDeserialiseFailure "PerasCertDB certificate file")
    . CBOR.deserialiseFromBytes dec

{- Version 1 -}

-- | Framing of a 'CertFileV1' file after the version, given the bytes of the
-- version and the payload. Inverse of 'checkCertFileV1'.
frameCertFileV1 ::
  -- | File version bytes
  BSL.ByteString ->
  -- | Payload bytes
  BSL.ByteString ->
  BSL.ByteString
frameCertFileV1 versionBytes payload =
  -- The @payload@ is /last/ so that we get it as the unconsumed suffix
  -- when deserialising the leading version and CRC.
  crc <> payload
 where
  crc = serialize $ getCRC (computeCRC (versionBytes <> payload))

-- | Payload encoder of 'CertFileV1'. Inverse of 'decodeCertPayloadV1'.
encodeCertPayloadV1 ::
  EncodeDisk blk (PerasCert blk) =>
  CodecConfig blk ->
  WithArrivalTime (ValidatedPerasCert blk) ->
  Encoding
encodeCertPayloadV1 ccfg (WithArrivalTime arrivalTime (ValidatedPerasCert cert boost)) =
  encodeListLen 3
    <> toCBOR arrivalTime
    <> toCBOR boost
    <> encodeDisk ccfg cert

-- | Integrity check of what follows the version in a 'CertFileV1' file, given
-- the bytes of the version and the remainder of the file.
checkCertFileV1 ::
  PerasRoundNo ->
  -- | File version bytes
  BSL.ByteString ->
  -- | Rest of the file bytes
  BSL.ByteString ->
  Either CertFileError CertFilePayload
checkCertFileV1 roundNo versionBytes afterVersion = do
  -- Deserialising only the CRC leaves the inline payload as the unconsumed
  -- suffix. Together with the leading version bytes, this is exactly the
  -- byte range the CRC was computed over on write.
  (payload, expectedCRC) <- decodeLeading roundNo decodeCRC afterVersion
  unless (getCRC (computeCRC (versionBytes <> payload)) == expectedCRC) $
    Left $
      CertFileChecksumMismatch roundNo
  Right (CertFilePayload CertFileV1 payload)
 where
  decodeCRC :: Decoder s Word32
  decodeCRC = fromCBOR

-- | Payload decoder of 'CertFileV1'.
decodeCertPayloadV1 ::
  DecodeDisk blk (PerasCert blk) =>
  CodecConfig blk ->
  Decoder s (WithArrivalTime (ValidatedPerasCert blk))
decodeCertPayloadV1 ccfg = do
  decodeListLenOf 3
  arrivalTime <- fromCBOR
  boost <- fromCBOR
  cert <- decodeDisk ccfg
  pure $ WithArrivalTime arrivalTime (ValidatedPerasCert cert boost)

{-------------------------------------------------------------------------------
  On-disk storage: file layout
-------------------------------------------------------------------------------}

rootDir :: FsPath
rootDir = mkFsPath []

-- | Named after the round, so that the latest certificates can be selected
-- without deserialising every file.
certFileName :: PerasRoundNo -> String
certFileName roundNo = show (unPerasRoundNo roundNo) <> ".cert"

certFilePath :: PerasRoundNo -> FsPath
certFilePath roundNo = mkFsPath [certFileName roundNo]

-- | Inverse of 'certFileName'. Non-canonical names (e.g. @042.cert@) are
-- rejected, as 'certFilePath' would not point to them.
certRoundFromFileName :: String -> Maybe PerasRoundNo
certRoundFromFileName name = do
  roundNo <- PerasRoundNo <$> readMaybe (takeWhile isDigit name)
  guard (certFileName roundNo == name)
  pure roundNo
