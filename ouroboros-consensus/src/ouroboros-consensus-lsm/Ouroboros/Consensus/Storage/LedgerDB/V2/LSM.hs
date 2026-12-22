{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
-- Needed for @NoThunks (Table m k v b)@
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Implementation of the 'LedgerTablesHandle' interface with LSM trees.
module Ouroboros.Consensus.Storage.LedgerDB.V2.LSM
  ( -- * Backend API
    LSM
  , Backend (..)
  , Args (LSMArgs)
  , Trace (..)
  , LSM.LSMTreeTrace (..)
  , mkLSMArgsIO
  , stdMkBlockIOFS

    -- * Streaming
  , YieldArgs (YieldLSM)
  , mkLSMYieldArgs
  , mkExportedLSMYieldArgs
  , SinkArgs (SinkLSM)
  , mkLSMSinkArgs
  , mkExportedLSMSinkArgs

    -- * Standalone (exported) snapshots
  , lsmDbExportSnapshot
  , lsmDbImportSnapshot

    -- * Exported for tests
  , LSM.Salt
  , SomeHasFSAndBlockIO (..)

    -- * Disk cache policy
  , LSM.DiskCachePolicy (..)
  ) where

import Control.Exception (assert)
import qualified Control.Monad as Monad
import Control.Monad.Class.MonadThrow.Trans ()
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except
import Control.Monad.Trans.Maybe (MaybeT (..), maybeToExceptT)
import Control.ResourceRegistry
import Control.Tracer
import Data.ByteString (toStrict)
import qualified Data.ByteString.Builder as BS
import Data.ByteString.Char8 (readInt)
import qualified Data.Foldable as Foldable
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe
import Data.MemPack
import qualified Data.Primitive as P
import qualified Data.Primitive.ByteArray as PBA
import qualified Data.Set as Set
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Text as Text
import Data.Typeable
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import qualified Data.Vector.Primitive as VP
import Data.Void
import Data.Word
import Database.LSMTree (Salt, Session, Table)
import qualified Database.LSMTree as LSM
import GHC.Generics
import NoThunks.Class
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsProtocol
import qualified Ouroboros.Consensus.Ledger.Tables.Diff as Diff
import Ouroboros.Consensus.Ledger.Tables.Utils
import Ouroboros.Consensus.Storage.LedgerDB.API
import Ouroboros.Consensus.Storage.LedgerDB.Args
import Ouroboros.Consensus.Storage.LedgerDB.Snapshots
import Ouroboros.Consensus.Storage.LedgerDB.V2.Backend
import Ouroboros.Consensus.Storage.LedgerDB.V2.LedgerSeq
import Ouroboros.Consensus.Util (chunks, whenJust)
import Ouroboros.Consensus.Util.CRC
import Ouroboros.Consensus.Util.Enclose
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.IndexedMemPack
import qualified Streaming as S
import qualified Streaming.Prelude as S
import qualified System.Directory as D
import System.FS.API
import System.FS.API.Lazy (hGetAll, hPutAll)
import qualified System.FS.BlockIO.API as BIO
import System.FS.BlockIO.IO
import qualified System.FS.IO as FS
import System.FilePath
  ( makeRelative
  , splitDirectories
  , splitFileName
  , takeDirectory
  , takeFileName
  )
import qualified System.FilePath as F
import System.Random
import Prelude hiding (read)

-- | Type alias for convenience
type UTxOTable m = Table m TxInBytes TxOutBytes Void

instance NoThunks (Table m txin txout Void) where
  showTypeOf _ = "Table"
  wNoThunks _ _ = pure Nothing

data LSMClosedExn = LSMClosedExn
  deriving (Show, Exception)

-- | Export the snapshot with the given name out of the session.
type ExportSnapshot m = String -> m ()

{-------------------------------------------------------------------------------
  TxOuts
-------------------------------------------------------------------------------}

newtype TxOutBytes = TxOutBytes {unTxOutBytes :: LSM.RawBytes}

toTxOutBytes :: IndexedMemPack l blk (TxOut blk) => l blk EmptyMK -> TxOut blk -> TxOutBytes
toTxOutBytes st txout =
  let barr = indexedPackByteArray True st txout
   in TxOutBytes $ LSM.RawBytes (VP.Vector 0 (PBA.sizeofByteArray barr) barr)

fromTxOutBytes :: IndexedMemPack l blk (TxOut blk) => l blk EmptyMK -> TxOutBytes -> TxOut blk
fromTxOutBytes st (TxOutBytes (LSM.RawBytes vec)) =
  case indexedUnpack st vec of
    Left err ->
      error $
        unlines
          [ "There was an error deserializing a TxOut from the LSM backend."
          , "This will likely result in a restart-crash loop."
          , "The error: " <> show err
          ]
    Right v -> v

instance LSM.SerialiseValue TxOutBytes where
  serialiseValue = unTxOutBytes
  deserialiseValue = TxOutBytes

deriving via LSM.ResolveAsFirst TxOutBytes instance LSM.ResolveValue TxOutBytes

{-------------------------------------------------------------------------------
  TxIns
-------------------------------------------------------------------------------}

newtype TxInBytes = TxInBytes {unTxInBytes :: LSM.RawBytes}

toTxInBytes :: MemPack (TxIn blk) => Proxy blk -> TxIn blk -> TxInBytes
toTxInBytes _ txin =
  let barr = packByteArray True txin
   in TxInBytes $ LSM.RawBytes (VP.Vector 0 (PBA.sizeofByteArray barr) barr)

fromTxInBytes :: MemPack (TxIn blk) => Proxy blk -> TxInBytes -> TxIn blk
fromTxInBytes _ (TxInBytes (LSM.RawBytes vec)) =
  case unpack vec of
    Left err ->
      error $
        unlines
          [ "There was an error deserializing a TxIn from the LSM backend."
          , "This will likely result in a restart-crash loop."
          , "The error: " <> show err
          ]
    Right v -> v

instance LSM.SerialiseKey TxInBytes where
  serialiseKey = unTxInBytes
  deserialiseKey = TxInBytes

{-------------------------------------------------------------------------------
  LSM Handle management
-------------------------------------------------------------------------------}

closeLSMTable :: IOLike m => Tracer m LedgerDBV2Trace -> UTxOTable m -> m ()
closeLSMTable tracer t =
  encloseTimedWith (TraceLedgerTablesHandleClose >$< tracer) (LSM.closeTable t)

duplicateLSMTable ::
  IOLike m =>
  Tracer m LedgerDBV2Trace ->
  UTxOTable m ->
  m (UTxOTable m)
duplicateLSMTable tracer t = do
  encloseTimedWith (TraceLedgerTablesHandleDuplicate >$< tracer) $ LSM.duplicate t

{-------------------------------------------------------------------------------
  LedgerTablesHandle
-------------------------------------------------------------------------------}

type LSMConstraints blk =
  ( HasLedgerTables ExtLedgerState blk
  , MemPack (TxIn blk)
  , IndexedMemPack ExtLedgerState blk (TxOut blk)
  )

newLSMLedgerTablesHandle ::
  forall m blk.
  ( IOLike m
  , LSMConstraints blk
  ) =>
  Tracer m LedgerDBV2Trace ->
  ExportSnapshot m ->
  -- | The size of the tables
  Word64 ->
  UTxOTable m ->
  m (LedgerTablesHandle m blk)
newLSMLedgerTablesHandle tracer exportSnapshot utxosSize t =
  encloseTimedWith (TraceLedgerTablesHandleCreate >$< tracer) $ do
    pure
      LedgerTablesHandle
        { close = closeLSMTable tracer t
        , duplicateWithDiffs = implDuplicateWithDiffs tracer exportSnapshot t utxosSize
        , duplicate = implDuplicate utxosSize t tracer exportSnapshot
        , read = implRead tracer t
        , readRange = implReadRange t
        , readAll = implReadAll t
        , takeHandleSnapshot = implTakeHandleSnapshot tracer exportSnapshot t
        , tablesSize = fromIntegral utxosSize
        }

{-# INLINE implDuplicate #-}
{-# INLINE implRead #-}
{-# INLINE implReadRange #-}
{-# INLINE implReadAll #-}
{-# INLINE implDuplicateWithDiffs #-}
{-# INLINE implTakeHandleSnapshot #-}

implDuplicate ::
  ( IOLike m
  , LSMConstraints blk
  ) =>
  Word64 ->
  UTxOTable m ->
  Tracer m LedgerDBV2Trace ->
  ExportSnapshot m ->
  m (LedgerTablesHandle m blk)
implDuplicate size t tracer exportSnapshot =
  duplicateLSMTable tracer t
    >>= newLSMLedgerTablesHandle
      tracer
      exportSnapshot
      size

implDuplicateWithDiffs ::
  forall m blk mk.
  ( IOLike m
  , LSMConstraints blk
  ) =>
  Tracer m LedgerDBV2Trace ->
  ExportSnapshot m ->
  UTxOTable m ->
  Word64 ->
  ExtLedgerState blk mk ->
  ExtLedgerState blk DiffMK ->
  m (LedgerTablesHandle m blk)
implDuplicateWithDiffs tracer exportSnapshot t0 size _ !st1 = do
  t <- duplicateLSMTable tracer t0
  encloseTimedWith (TraceLedgerTablesHandleRead >$< tracer) $ do
    let LedgerTables (DiffMK (Diff.Diff diffs)) = projectLedgerTables st1
    let vec = V.create $ do
          vec' <- VM.new (Map.size diffs)
          Monad.foldM_
            (\idx (k, item) -> VM.write vec' idx (toTxInBytes (Proxy @blk) k, (f item)) >> pure (idx + 1))
            0
            $ Map.toList diffs
          pure vec'
    let (ins, dels) =
          Map.foldl'
            ( \(i, d) delta -> case delta of
                Diff.Insert{} -> (i + 1, d)
                Diff.Delete -> (i, d + 1)
            )
            (0, 0)
            diffs
    let size' =
          assert (size + ins >= size) $
            assert (size + ins - dels <= size + ins) $
              size + ins - dels

    encloseTimedWith (BackendTrace . SomeBackendTrace . LSMUpdate >$< tracer) $ LSM.updates t vec
    newLSMLedgerTablesHandle tracer exportSnapshot size' t
 where
  f (Diff.Insert v) = LSM.Insert (toTxOutBytes (forgetLedgerTables st1) v) Nothing
  f Diff.Delete = LSM.Delete

implRead ::
  forall m blk.
  ( IOLike m
  , LSMConstraints blk
  ) =>
  Tracer m LedgerDBV2Trace ->
  UTxOTable m ->
  ExtLedgerState blk EmptyMK ->
  LedgerTables blk KeysMK ->
  m (LedgerTables blk ValuesMK)
implRead tracer t st (LedgerTables (KeysMK keys)) =
  encloseTimedWith (TraceLedgerTablesHandleRead >$< tracer) $ do
    let vec' = V.create $ do
          vec <- VM.new (Set.size keys)
          Monad.foldM_
            (\i x -> VM.write vec i (toTxInBytes (Proxy @blk) x) >> pure (i + 1))
            0
            keys
          pure vec
    res <-
      encloseTimedWith (BackendTrace . SomeBackendTrace . LSMLookup >$< tracer) $ LSM.lookups t vec'
    pure
      . LedgerTables
      . ValuesMK
      . Foldable.foldl'
        ( \m (k, item) ->
            case item of
              LSM.Found v -> Map.insert (fromTxInBytes (Proxy @blk) k) (fromTxOutBytes st v) m
              LSM.NotFound -> m
              LSM.FoundWithBlob{} -> m
        )
        Map.empty
      $ V.zip vec' res

implReadRange ::
  forall m blk.
  (IOLike m, LSMConstraints blk) =>
  UTxOTable m ->
  ExtLedgerState blk EmptyMK ->
  (Maybe (TxIn blk), Int) ->
  m (LedgerTables blk ValuesMK, Maybe (TxIn blk))
implReadRange table st (mPrev, num) = do
  entries <- maybe cursorFromStart cursorFromKey mPrev
  pure
    ( LedgerTables
        . ValuesMK
        . V.foldl'
          ( \m -> \case
              LSM.Entry k v -> Map.insert (fromTxInBytes (Proxy @blk) k) (fromTxOutBytes st v) m
              LSM.EntryWithBlob{} -> m
          )
          Map.empty
        $ entries
    , case snd <$> V.unsnoc entries of
        Nothing -> Nothing
        Just (LSM.Entry k _) -> Just (fromTxInBytes (Proxy @blk) k)
        Just (LSM.EntryWithBlob k _ _) -> Just (fromTxInBytes (Proxy @blk) k)
    )
 where
  cursorFromStart = LSM.withCursor table (LSM.take num)
  -- Here we ask for one value more and we drop one value because the
  -- cursor returns also the key at which it was opened.
  cursorFromKey k = fmap (V.drop 1) $ LSM.withCursorAtOffset table (toTxInBytes (Proxy @blk) k) (LSM.take $ num + 1)

implReadAll ::
  ( IOLike m
  , LSMConstraints blk
  ) =>
  UTxOTable m ->
  ExtLedgerState blk EmptyMK ->
  m (LedgerTables blk ValuesMK)
implReadAll t st =
  let readAll' m = do
        (v, n) <- implReadRange t st (m, 100000)
        maybe (pure v) (fmap (ltliftA2 unionValues v) . readAll' . Just) n
   in readAll' Nothing

implTakeHandleSnapshot ::
  IOLike m =>
  Tracer m LedgerDBV2Trace -> ExportSnapshot m -> UTxOTable m -> t -> String -> m (Maybe a)
implTakeHandleSnapshot tracer exportSnapshot t _ snapshotName = do
  encloseTimedWith (BackendTrace . SomeBackendTrace . LSMSnap >$< tracer) $
    LSM.saveSnapshot
      (fromString snapshotName)
      (LSM.SnapshotLabel $ Text.pack $ "UTxO table")
      t
  exportSnapshot snapshotName
  pure Nothing

{-------------------------------------------------------------------------------
  SnapshotManager
-------------------------------------------------------------------------------}

-- | Snapshots in LSM trees are split in two parts for now:
--
-- - The @state@ and @meta@ files in the usual location (@./ledger/<slotno>@ in
--   the ChainDB).
--
-- - The ledger tables, which are stored in the LSM-trees session directory,
--   under a @./lsm/snapshots/<slotno>@ directory.
--
-- Note that the name of the folder in which the @state@ file is and the name of
-- the snapshot in the LSM-trees directory have to match. This means that if the
-- user adds a suffix to the snapshot renaming the directory
-- @./ledger/<slotno>@, they will also have to rename the directory
-- @./lsm/snapshots/<slotno>@. Otherwise the initialization logic will exit with
-- failure saying that the snapshot was not found.
--
-- There is [an issue open in
-- LSM-trees](https://github.com/IntersectMBO/lsm-tree/issues/272) such that the
-- ledger tables part of the snapshot could also be stored in the
-- @./ledger/<slotno>@ directory, but it is not implemented yet.
snapshotManager ::
  ( IOLike m
  , LedgerDbSerialiseConstraints blk
  , LedgerSupportsProtocol blk
  ) =>
  Session m ->
  CodecConfig blk ->
  Tracer m (TraceSnapshotEvent blk) ->
  SomeHasFS m ->
  SnapshotManager m blk (StateRef m blk)
snapshotManager session ccfg tracer fs =
  SnapshotManager
    { listSnapshots = defaultListSnapshots fs
    , deleteSnapshotIfTemporary = implDeleteSnapshotIfTemporary session fs tracer
    , takeSnapshot = implTakeSnapshot ccfg tracer fs
    }

{-# INLINE implTakeSnapshot #-}
{-# INLINE implDeleteSnapshotIfTemporary #-}

implTakeSnapshot ::
  ( IOLike m
  , LedgerDbSerialiseConstraints blk
  , LedgerSupportsProtocol blk
  ) =>
  CodecConfig blk ->
  Tracer m (TraceSnapshotEvent blk) ->
  SomeHasFS m ->
  Maybe String ->
  StateRef m blk ->
  m (Maybe (DiskSnapshot, RealPoint blk))
implTakeSnapshot ccfg tracer shfs@(SomeHasFS hasFs) suffix st =
  case pointToWithOriginRealPoint (castPoint (getTip $ state st)) of
    Origin -> return Nothing
    NotOrigin t -> do
      let number = unSlotNo (realPointSlot t)
          snapshot = DiskSnapshot number suffix
      diskSnapshots <- defaultListSnapshots shfs
      if List.any (== DiskSnapshot number suffix) diskSnapshots
        then
          return Nothing
        else do
          let sz = tablesSize (tables st)
          encloseTimedWith (TookSnapshot snapshot t >$< tracer) $
            writeSnapshot sz snapshot
          return $ Just (snapshot, t)
 where
  writeSnapshot sz ds = do
    createDirectoryIfMissing hasFs True $ snapshotToDirPath ds
    crc1 <- writeExtLedgerState shfs (encodeDiskExtLedgerState ccfg) (snapshotToStatePath ds) $ state st
    crc2 <- takeHandleSnapshot (tables st) (state st) $ snapshotToDirName ds
    writeUTxOSizeFile hasFs (snapshotToUTxOSizeFilePath ds) sz
    writeSnapshotMetadata shfs ds $
      SnapshotMetadata
        { snapshotBackend = UTxOHDLSMSnapshot
        , snapshotChecksum = maybe crc1 (crcOfConcat crc1) crc2
        , snapshotTablesCodecVersion = TablesCodecVersion1
        }

snapshotToUTxOSizeFilePath :: DiskSnapshot -> FsPath
snapshotToUTxOSizeFilePath ds = snapshotToDirPath ds </> mkFsPath ["utxoSize"]

writeUTxOSizeFile :: MonadThrow f => HasFS f h -> FsPath -> Int -> f ()
writeUTxOSizeFile hasFs p sz =
  Monad.void $ withFile hasFs p (WriteMode MustBeNew) $ \h ->
    hPutAll hasFs h $ BS.toLazyByteString $ BS.intDec sz

readUTxOSizeFile :: MonadThrow m => HasFS m h -> FsPath -> ExceptT (SnapshotFailure blk) m Word64
readUTxOSizeFile hfs p = do
  exists <- lift $ doesFileExist hfs p
  Monad.unless exists $ throwE (InitFailureRead ReadSnapshotDataCorruption)
  maybeToExceptT (InitFailureRead ReadSnapshotDataCorruption) $
    MaybeT $
      withFile hfs p ReadMode $ \h ->
        ( \case
            Nothing -> Nothing
            Just i ->
              if i < 0
                then Nothing
                else Just (fromIntegral i)
        )
          . fmap fst
          . readInt
          . toStrict
          <$> hGetAll hfs h

-- | Delete snapshot from disk and also from the LSM tree database.
implDeleteSnapshotIfTemporary ::
  forall m blk.
  IOLike m =>
  Session m ->
  SomeHasFS m ->
  Tracer m (TraceSnapshotEvent blk) ->
  DiskSnapshot ->
  m ()
implDeleteSnapshotIfTemporary
  session
  (SomeHasFS HasFS{doesDirectoryExist, removeDirectoryRecursive})
  tracer
  ss =
    Monad.when (diskSnapshotIsTemporary ss) $ do
      -- If an exception comes up while trying to delete snapshots we just
      -- swallow it and continue. We don't really care if the snapshot was half
      -- written or whatever, as the running node does not use existing
      -- snapshots.
      mapM_ (try @m @SomeException) [deleteState, deleteLsmTable]
      traceWith tracer (DeletedSnapshot ss)
   where
    deleteState = do
      let p = snapshotToDirPath ss
      exists <- doesDirectoryExist p
      Monad.when exists (removeDirectoryRecursive p)

    deleteLsmTable =
      LSM.deleteSnapshot
        session
        (fromString $ show (dsNumber ss) <> maybe "" ("_" <>) (dsSuffix ss))

{-------------------------------------------------------------------------------
  Creating the first handle
-------------------------------------------------------------------------------}

-- | Read snapshot from disk.
--
--   Fail on data corruption, i.e. when the checksum of the read data differs
--   from the one tracked by @'DiskSnapshot'@.
loadSnapshot ::
  forall blk m.
  ( LedgerDbSerialiseConstraints blk
  , LedgerSupportsProtocol blk
  , LSMConstraints blk
  , IOLike m
  ) =>
  Tracer m LedgerDBV2Trace ->
  CodecConfig blk ->
  SomeHasFS m ->
  Session m ->
  ExportSnapshot m ->
  LSM.DiskCachePolicy ->
  DiskSnapshot ->
  ExceptT (SnapshotFailure blk) m (StateRef m blk, RealPoint blk)
loadSnapshot tracer ccfg fs@(SomeHasFS hfs) session exportSnapshot cachePolicy ds = do
  fileEx <- lift $ doesFileExist hfs (snapshotToDirPath ds)
  Monad.when fileEx $ throwE $ InitFailureRead ReadSnapshotIsLegacy
  snapshotMeta <-
    withExceptT (InitFailureRead . ReadMetadataError (snapshotToMetadataPath ds)) $
      loadSnapshotMetadata fs ds
  Monad.when (snapshotBackend snapshotMeta /= UTxOHDLSMSnapshot) $
    throwE $
      InitFailureRead $
        ReadMetadataError (snapshotToMetadataPath ds) MetadataBackendMismatch
  (extLedgerSt, checksumAsRead) <-
    withExceptT (InitFailureRead . ReadSnapshotFailed) $
      readExtLedgerState fs (decodeDiskExtLedgerState ccfg) (snapshotToStatePath ds)
  msz <- readUTxOSizeFile hfs (snapshotToUTxOSizeFilePath ds)
  case pointToWithOriginRealPoint (castPoint (getTip extLedgerSt)) of
    Origin -> throwE InitFailureGenesis
    NotOrigin pt -> do
      values <-
        lift $
          encloseTimedWith (TraceLedgerTablesHandleCreateFirst >$< tracer) $
            LSM.openTableFromSnapshotWith
              LSM.noTableConfigOverride{LSM.overrideDiskCachePolicy = Just cachePolicy}
              session
              (fromString $ snapshotToDirName ds)
              (LSM.SnapshotLabel $ Text.pack $ "UTxO table")

      h <- lift $ newLSMLedgerTablesHandle tracer exportSnapshot msz values
      Monad.when
        (checksumAsRead /= snapshotChecksum snapshotMeta)
        $ throwE
        $ InitFailureRead
          ReadSnapshotDataCorruption
      pure (StateRef extLedgerSt h, pt)

-- | Create the initial LSM table from values, which should happen only at
-- Genesis.
tableFromValuesMK ::
  forall m blk.
  ( IOLike m
  , LSMConstraints blk
  ) =>
  Tracer m LedgerDBV2Trace ->
  Session m ->
  LSM.DiskCachePolicy ->
  ExtLedgerState blk EmptyMK ->
  LedgerTables blk ValuesMK ->
  m (UTxOTable m, Word64)
tableFromValuesMK tracer session cachePolicy st (LedgerTables (ValuesMK values)) = do
  table <-
    encloseTimedWith (TraceLedgerTablesHandleCreateFirst >$< tracer) $
      LSM.newTableWith (LSM.defaultTableConfig{LSM.confDiskCachePolicy = cachePolicy}) session
  mapM_ (go table) $ chunks 1000 $ Map.toList values
  pure (table, fromIntegral $ Map.size values)
 where
  go table items =
    LSM.inserts table $
      V.fromListN (length items) $
        map (\(k, v) -> (toTxInBytes (Proxy @blk) k, toTxOutBytes st v, Nothing)) items

{-------------------------------------------------------------------------------
  Helpers
-------------------------------------------------------------------------------}

stdMkBlockIOFS ::
  FilePath -> WithTempRegistry st IO (SomeHasFSAndBlockIO IO)
stdMkBlockIOFS fastStoragePath = do
  uncurry SomeHasFSAndBlockIO
    <$> allocateTemp
      (ioHasBlockIO (MountPoint fastStoragePath) defaultIOCtxParams{ioctxIOWaitMetrics = False})
      (\(_, bio) -> BIO.close bio >> pure True)
      impossibleToNotTransfer

{-------------------------------------------------------------------------------
  Backend
-------------------------------------------------------------------------------}

type data LSM

-- | Create arguments for initializing the LedgerDB using the LSM-trees backend.
mkLSMArgsIO ::
  ( LedgerSupportsProtocol blk
  , LedgerDbSerialiseConstraints blk
  ) =>
  Proxy blk ->
  -- | LSM database path, relative to the FS root.
  FilePath ->
  -- | LSM export path, relative to the FS root.
  Maybe FilePath ->
  -- | Root for the LSM filesystem.
  FilePath ->
  -- | Disk cache policy for the UTxO table, see 'LSM.DiskCachePolicy'.
  LSM.DiskCachePolicy ->
  StdGen ->
  (LedgerDbBackendArgs IO blk, StdGen)
mkLSMArgsIO _ fpDb fpExport fastStorage cachePolicy gen =
  let (lsmSalt, gen') = genWord64 gen
   in ( LedgerDbBackendArgsV2 $
          SomeBackendArgs $
            LSMArgs
              (mkFsPath $ splitDirectories fpDb)
              (fmap (mkFsPath . splitDirectories) fpExport)
              lsmSalt
              cachePolicy
              (stdMkBlockIOFS fastStorage)
      , gen'
      )

instance
  ( LedgerSupportsProtocol blk
  , IOLike m
  , LedgerDbSerialiseConstraints blk
  , HasLedgerTables LedgerState blk
  ) =>
  Backend m LSM blk
  where
  data Args m LSM
    = LSMArgs
        FsPath
        -- \^ The file path relative to the fast storage directory in which the LSM
        -- trees database will be located.
        (Maybe FsPath)
        -- \^ The file path relative to the fast storage directory in which the LSM
        -- trees database will dump its exports.
        Salt
        LSM.DiskCachePolicy
        -- \^ The disk cache policy to use for UTxO table reads/writes.
        (forall st. WithTempRegistry st m (SomeHasFSAndBlockIO m))

  data Resources m LSM = LSMResources
    { sessionResource :: !(Session m)
    , exportSnapshotResource :: !(ExportSnapshot m)
    , someHasFSAndBlockIO :: !(SomeHasFSAndBlockIO m)
    , cachePolicyResource :: !LSM.DiskCachePolicy
    }
    deriving Generic

  data Trace LSM
    = LSMTreeTrace !LSM.LSMTreeTrace
    | LSMLookup EnclosingTimed
    | LSMUpdate EnclosingTimed
    | LSMSnap EnclosingTimed
    | LSMOpenSession EnclosingTimed
    | -- \| A warning: the export directory holds this many exported snapshots,
      -- at least twice the number of snapshots the LedgerDB keeps on disk.
      -- The node never deletes exported snapshots, so that the operator has
      -- time to sign and upload them; the operator should remove those they
      -- no longer need.
      LSMManyExportedSnapshots FsPath Int
    deriving Show

  mkResources _ trcr numSnapshots (LSMArgs pathDb pathExp salt cachePolicy mkFS) _ = do
    sblockio@(SomeHasFSAndBlockIO fs blockio) <- mkFS
    lift $ createDirectoryIfMissing fs True pathDb
    whenJust pathExp (lift . createDirectoryIfMissing fs True)
    session <-
      allocateTemp
        ( encloseTimedWith (BackendTrace . SomeBackendTrace . LSMOpenSession >$< trcr) $
            LSM.openSession
              (BackendTrace . SomeBackendTrace . LSMTreeTrace >$< trcr)
              fs
              blockio
              salt
              pathDb
        )
        (\s -> LSM.closeSession s >> pure True)
        impossibleToNotTransfer
    -- Each snapshot is exported to its own @<pathExp>/<name>@, which is where
    -- @snapshot-converter@ looks for it. 'LSM.exportSnapshot' requires that
    -- directory not to exist, so remove what an earlier export left there.
    let exportSnap = case pathExp of
          Nothing -> const (pure ())
          Just p -> \snap -> do
            let dest = p </> mkFsPath [snap]
            whenM (doesDirectoryExist fs dest) $ removeDirectoryRecursive fs dest
            LSM.exportSnapshot session (LSM.toSnapshotName snap) dest
            exported <- Set.size <$> listDirectory fs p
            Monad.when (exported >= 2 * fromIntegral (getNumOfDiskSnapshots numSnapshots)) $
              traceWith trcr $
                BackendTrace $
                  SomeBackendTrace $
                    LSMManyExportedSnapshots p exported
    pure (LSMResources session exportSnap sblockio cachePolicy)

  releaseResources _ (LSMResources session _ (SomeHasFSAndBlockIO _ blockio) _) = do
    LSM.closeSession session
    BIO.close blockio

  openStateRefFromSnapshot trcr ccfg shfs res ds = do
    loadSnapshot
      trcr
      ccfg
      shfs
      (sessionResource res)
      (exportSnapshotResource res)
      (cachePolicyResource res)
      ds

  createAndPopulateStateRefFromGenesis trcr res st = do
    let st' = forgetLedgerTables st
    (table, sz) <-
      tableFromValuesMK trcr (sessionResource res) (cachePolicyResource res) st' (ltprj st)
    StateRef st' <$> newLSMLedgerTablesHandle trcr (exportSnapshotResource res) sz table

  snapshotManager _ res = Ouroboros.Consensus.Storage.LedgerDB.V2.LSM.snapshotManager (sessionResource res)

instance
  ( LSMConstraints blk
  , IOLike m
  ) =>
  StreamingBackend m LSM blk
  where
  data YieldArgs m LSM blk
    = -- \| Yield an LSM snapshot
      YieldLSM
        Int
        (LedgerTablesHandle m blk)
        -- \| Only to be closed by 'releaseYieldArgs'
        (Session m)
        -- \| Only to be closed by 'releaseYieldArgs'
        (SomeHasFSAndBlockIO m)
        -- \| Cleanup hook run by 'releaseYieldArgs' /after/ the session has been
        -- closed. Used to remove the temporary scratch session created when
        -- yielding from a standalone (exported) snapshot. 'pure ()' for a plain
        -- database yield.
        (m ())

  data SinkArgs m LSM blk
    = SinkLSM
        -- \| Chunk size
        Int
        -- \| LedgerDB snapshot fs
        (SomeHasFS m)
        -- \| Only to be closed by 'releaseSinkArgs'
        (SomeHasFSAndBlockIO m)
        -- \| DiskSnapshot
        DiskSnapshot
        (Session m)
        -- \| \"After save\" hook, run by 'sink' /while the session is still
        -- open/, right after the snapshot has been saved into it. Used to
        -- export the freshly saved snapshot to a standalone directory. 'pure ()'
        -- for a plain database sink.
        (m ())
        -- \| Cleanup hook run by 'releaseSinkArgs' /after/ the session has been
        -- closed. Used to remove the temporary scratch session created when
        -- sinking to a standalone (exported) snapshot. 'pure ()' for a plain
        -- database sink.
        (m ())

  releaseYieldArgs (YieldLSM _ hdl session (SomeHasFSAndBlockIO _ bio) cleanup) = do
    close hdl
    LSM.closeSession session
    cleanup
    BIO.close bio

  releaseSinkArgs (SinkLSM _ _ (SomeHasFSAndBlockIO _ bio) _ session _afterSave cleanup) = do
    LSM.closeSession session
    cleanup
    BIO.close bio

  yield _ (YieldLSM chunkSize hdl _ _ _) = yieldLsmS chunkSize hdl

  sink _ (SinkLSM chunkSize shfs _ ds session afterSave _cleanup) =
    sinkLsmS chunkSize shfs ds session afterSave

data SomeHasFSAndBlockIO m where
  SomeHasFSAndBlockIO ::
    (Eq h, Typeable h) => HasFS m h -> BIO.HasBlockIO m h -> SomeHasFSAndBlockIO m

instance IOLike m => NoThunks (Resources m LSM) where
  wNoThunks _ (LSMResources _ _ (SomeHasFSAndBlockIO _ _) _) = pure Nothing

{-------------------------------------------------------------------------------
  Streaming
-------------------------------------------------------------------------------}

yieldLsmS ::
  Monad m =>
  Int ->
  LedgerTablesHandle m blk ->
  Yield m blk
yieldLsmS readChunkSize tb hint k = do
  r <- k (go (Nothing, readChunkSize))
  lift $ S.effects r
 where
  go p = do
    (LedgerTables (ValuesMK values), mx) <- lift $ S.lift $ readRange tb hint p
    if Map.null values
      then pure $ pure Nothing
      else do
        S.each $ Map.toList values
        go (mx, readChunkSize)

sinkLsmS ::
  forall m blk.
  ( MonadAsync m
  , MonadMVar m
  , MonadThrow (STM m)
  , MonadMask m
  , MonadST m
  , MonadEvaluate m
  , LSMConstraints blk
  ) =>
  Int ->
  SomeHasFS m ->
  DiskSnapshot ->
  Session m ->
  -- | \"After save\" hook, run while the session is still open, right after the
  -- snapshot has been saved into it.
  m () ->
  Sink m blk
sinkLsmS writeChunkSize (SomeHasFS hfs) ds session afterSave st stream = do
  r <-
    bracket
      (lift $ LSM.newTable session)
      (lift . LSM.closeTable)
      ( \lsmTable -> do
          (r, utxosSize) <- go (0 :: Int) lsmTable writeChunkSize mempty stream
          lift $
            LSM.saveSnapshot
              (LSM.toSnapshotName (snapshotToDirName ds))
              (LSM.SnapshotLabel $ T.pack "UTxO table")
              lsmTable
          lift $ writeUTxOSizeFile hfs (snapshotToUTxOSizeFilePath ds) utxosSize
          lift afterSave
          pure r
      )
  pure (fmap (,Nothing) r)
 where
  writeToTable :: UTxOTable m -> [(TxIn blk, TxOut blk)] -> m ()
  writeToTable lsmTable accUTxOs =
    LSM.inserts lsmTable $
      V.fromList
        [(toTxInBytes (Proxy @blk) txin, toTxOutBytes st txout, Nothing) | (txin, txout) <- accUTxOs]

  go utxosSize lsmTable 0 accUTxOs stream' = do
    lift $ writeToTable lsmTable accUTxOs
    go utxosSize lsmTable writeChunkSize mempty stream'
  go utxosSize lsmTable numToRead accUTxOs stream' = do
    mItem <- S.next stream'
    case mItem of
      Left r -> do
        lift $ writeToTable lsmTable accUTxOs
        pure (r, utxosSize)
      Right (item, stream'') -> go (utxosSize + 1) lsmTable (numToRead - 1) (item : accUTxOs) stream''

-- | Create Yield arguments for LSM
mkLSMYieldArgs ::
  ( IOLike m
  , LSMConstraints blk
  ) =>
  -- | The filepath in which the LSM database lives. Must not have a trailing slash!
  FilePath ->
  -- | The complete name of the snapshot to open, so @<slotno>[_<suffix>]@.
  DiskSnapshot ->
  -- | Usually 'stdMkBlockIOFS'
  (FilePath -> WithTempRegistry () m (SomeHasFSAndBlockIO m)) ->
  -- | Usually 'newStdGen'
  (m StdGen) ->
  m (YieldArgs m LSM blk)
mkLSMYieldArgs lsmDbPath ds mkFS mkGen = do
  shfsbio@(SomeHasFSAndBlockIO hasFS blockIO) <-
    -- The Yield args will be created in the alloc step of a bracket so we do the
    -- 'runWithTempRegistry' here as the resource will be closed by the outer
    -- bracket anyways.
    runWithTempRegistry $ (\x -> (x, ())) <$> mkFS lsmDbPath
  salt <- fst . genWord64 <$> mkGen
  session <- LSM.openSession nullTracer hasFS blockIO salt (mkFsPath [])
  tb <-
    LSM.openTableFromSnapshot
      session
      (LSM.toSnapshotName (snapshotToDirName ds))
      (LSM.SnapshotLabel $ T.pack "UTxO table")
  h <- newLSMLedgerTablesHandle nullTracer (const (pure ())) 0 tb
  pure $ YieldLSM 1000 h session shfsbio (pure ())

-- | Create Yield arguments for a standalone (exported) LSM snapshot.
--
-- Unlike 'mkLSMYieldArgs', which reads a snapshot out of a live LSM database,
-- this opens a /temporary/ scratch session next to the exported snapshot,
-- imports the exported snapshot into it, and then streams it as usual. The
-- scratch session is removed by 'releaseYieldArgs'.
--
-- The scratch session is created in the parent directory of the exported
-- snapshot, so that it lives on the same volume (a requirement of importing).
mkExportedLSMYieldArgs ::
  ( IOLike m
  , LSMConstraints blk
  ) =>
  -- | The directory containing the exported snapshot. Must not have a trailing
  -- slash!
  FilePath ->
  -- | The complete name of the snapshot, so @<slotno>[_<suffix>]@.
  DiskSnapshot ->
  -- | Usually 'stdMkBlockIOFS'
  (FilePath -> WithTempRegistry () m (SomeHasFSAndBlockIO m)) ->
  -- | Usually 'ioHasFS'
  (FilePath -> SomeHasFS m) ->
  -- | Usually 'newStdGen'
  (m StdGen) ->
  m (YieldArgs m LSM blk)
mkExportedLSMYieldArgs exportDir ds mkFSBIO mkFS mkGen = do
  shfsbio@(SomeHasFSAndBlockIO hasFS blockIO) <-
    runWithTempRegistry $ (\x -> (x, ())) <$> mkFSBIO (takeDirectory exportDir)
  nonce <- hACK_GET_SALT_FROM_BLOOMFILTER mkGen $ mkFS exportDir
  let scratch = scratchSessionPath nonce
  freshDirectory hasFS scratch
  let snapName = LSM.toSnapshotName (snapshotToDirName ds)
  session <-
    LSM.newSession
      nullTracer
      hasFS
      blockIO
      nonce
      scratch
  LSM.importSnapshot
    session
    snapName
    (mkFsPath [takeFileName exportDir])
  tb <-
    LSM.openTableFromSnapshot
      session
      snapName
      (LSM.SnapshotLabel $ T.pack "UTxO table")
  -- A scratch session used only for reading; it never exports snapshots.
  h <- newLSMLedgerTablesHandle nullTracer (const (pure ())) 0 tb
  pure $ YieldLSM 1000 h session shfsbio (removeDirectoryRecursive hasFS scratch)

-- | Create Sink arguments for a standalone (exported) LSM snapshot.
--
-- Unlike 'mkLSMSinkArgs', which sinks into a live LSM database, this sinks into
-- a /temporary/ scratch session next to the destination directory, and then
-- exports the resulting snapshot to that directory (see 'LSM.exportSnapshot').
-- The scratch session is removed by 'releaseSinkArgs'.
--
-- The scratch session is created in the parent directory of the destination, so
-- that it lives on the same volume (a requirement of 'LSM.exportSnapshot').
mkExportedLSMSinkArgs ::
  IOLike m =>
  -- | The destination directory for the exported snapshot. It will be
  -- (re)created, and must not have a trailing slash!
  FilePath ->
  -- | The complete name of the snapshot, so @<slotno>[_<suffix>]@.
  DiskSnapshot ->
  -- | Usually 'ioHasFS', for the LedgerDB snapshot (@state@/@meta@) files.
  SomeHasFS m ->
  -- | Usually 'stdMkBlockIOFS'
  (FilePath -> WithTempRegistry () m (SomeHasFSAndBlockIO m)) ->
  -- | Usually 'newStdGen'
  (m StdGen) ->
  m (SinkArgs m LSM blk)
mkExportedLSMSinkArgs exportDir ds snapFs mkBlockIOFS mkGen = do
  shfsbio@(SomeHasFSAndBlockIO hasFS blockIO) <-
    runWithTempRegistry $ (\x -> (x, ())) <$> mkBlockIOFS (takeDirectory exportDir)
  (nonce, gen') <- genWord64 <$> mkGen
  let salt = fst $ genWord64 gen'
      scratch = scratchSessionPath nonce
      exportFsPath = mkFsPath [takeFileName exportDir]
  freshDirectory hasFS scratch
  -- 'LSM.exportSnapshot' requires the destination directory to not exist.
  whenM (doesDirectoryExist hasFS exportFsPath) $
    removeDirectoryRecursive hasFS exportFsPath
  session <- LSM.newSession nullTracer hasFS blockIO salt scratch
  let afterSave =
        LSM.exportSnapshot session (LSM.toSnapshotName (snapshotToDirName ds)) exportFsPath
  pure (SinkLSM 1000 snapFs shfsbio ds session afterSave (removeDirectoryRecursive hasFS scratch))

-- | Export a snapshot out of a (offline) LSM database into a standalone
-- directory, which must not exist yet.
--
-- The database session and the destination must live on the same volume.
lsmDbExportSnapshot ::
  -- | The LSM database (session) directory.
  FilePath ->
  -- | The name of the snapshot to export, so @<slotno>[_<suffix>]@.
  String ->
  -- | The destination directory, which must not exist yet.
  FilePath ->
  IO ()
lsmDbExportSnapshot dbPath snapName exportDir = do
  salt <- fst . genWord64 <$> newStdGen
  withRootFS $ \hasFS blockIO -> do
    sessionDir <- toRootFsPath dbPath
    exportFs <- toRootFsPath exportDir
    bracket
      (LSM.openSession nullTracer hasFS blockIO salt sessionDir)
      LSM.closeSession
      (\session -> LSM.exportSnapshot session (LSM.toSnapshotName snapName) exportFs)

-- | Import a snapshot from a standalone directory into a new (offline) LSM
-- database, created at the given (empty or absent) directory.
--
-- The database session and the source must live on the same volume.
lsmDbImportSnapshot ::
  -- | The LSM database (session) directory. Created if it does not exist; must
  -- be empty otherwise.
  FilePath ->
  -- | The name to give the imported snapshot, so @<slotno>[_<suffix>]@.
  String ->
  -- | The source directory containing the exported snapshot.
  FilePath ->
  IO ()
lsmDbImportSnapshot dbPath snapName srcDir =
  withRootFS $ \hasFS blockIO -> do
    sessionDir <- toRootFsPath dbPath
    srcFs <- toRootFsPath srcDir
    createDirectoryIfMissing hasFS True sessionDir
    salt <- hACK_GET_SALT_FROM_BLOOMFILTER newStdGen $ SomeHasFS $ FS.ioHasFS $ MountPoint srcDir

    bracket
      ( LSM.newSession
          nullTracer
          hasFS
          blockIO
          salt
          sessionDir
      )
      LSM.closeSession
      (\s -> LSM.importSnapshot s (LSM.toSnapshotName snapName) srcFs)

-- HACK: while we wait for https://github.com/IntersectMBO/lsm-tree/pull/855
--
-- Read the salt from one of the bloomfilter files in the snapshot.
hACK_GET_SALT_FROM_BLOOMFILTER ::
  forall m.
  IOLike m =>
  -- | To generate a salt if we don't get it from an existing bloom filter
  m StdGen ->
  -- | A FS anchored at the exported LSM snapshot.
  SomeHasFS m ->
  m Salt
hACK_GET_SALT_FROM_BLOOMFILTER gen (SomeHasFS fs) = do
  files <- listDirectory fs (mkFsPath [])
  case List.find ((".filter" ==) . F.takeExtension) files of
    Just f ->
      withFile fs (mkFsPath [f]) ReadMode $ \h -> do
        -- We read exactly 24 bytes
        header <- hGetByteArrayExactly fs h 24
        -- We then read the 3rd Word64 from those bytes, which happens to be the
        -- Salt of the filter.
        --
        -- Can be inspected in Bash with:
        --
        -- @
        -- echo "ibase=16; $(hexdump -s 16 -n 8 -e '1/8 "%X"' path/to/nnn.filter)" | bc
        -- @
        pure $ P.indexByteArray header 2 :: m LSM.Salt
    Nothing ->
      fst . genWord64 <$> gen
 where
  hGetByteArrayExactly hfs h len = do
    buf <- P.newByteArray len
    _ <- hGetBufExactly hfs h buf 0 (fromIntegral len)
    P.unsafeFreezeByteArray buf

-- | Mount the filesystem at the root, run an action with the resulting handles,
-- and close the underlying block IO afterwards.
--
-- Mounting at the root means that any 'FsPath' (the session directory itself,
-- as well as the import/export directories) can be expressed relative to a
-- single mount point, even when they live in unrelated parts of the filesystem
-- (as long as they are on the same volume, which the caller must guarantee).
withRootFS ::
  (forall h. (Eq h, Typeable h) => HasFS IO h -> BIO.HasBlockIO IO h -> IO a) ->
  IO a
withRootFS act = do
  SomeHasFSAndBlockIO hasFS blockIO <-
    runWithTempRegistry $ (\x -> (x, ())) <$> stdMkBlockIOFS "/"
  act hasFS blockIO
    `finally` BIO.close blockIO

-- | A 'FsPath' (relative to the filesystem root) for a temporary scratch
-- session directory, named after a nonce to make collisions unlikely.
scratchSessionPath :: Word64 -> FsPath
scratchSessionPath nonce = mkFsPath ["lsm-convert-scratch-" <> show nonce]

-- | Interpret a (possibly relative) 'FilePath' as a 'FsPath' relative to the
-- filesystem root, so that it can be used with a session mounted at the root.
toRootFsPath :: FilePath -> IO FsPath
toRootFsPath p = do
  absPath <- D.makeAbsolute p
  pure $ mkFsPath $ splitDirectories $ makeRelative "/" absPath

-- | Ensure a directory exists and is empty.
freshDirectory :: Monad m => HasFS m h -> FsPath -> m ()
freshDirectory hasFS p = do
  whenM (doesDirectoryExist hasFS p) $ removeDirectoryRecursive hasFS p
  createDirectoryIfMissing hasFS True p

whenM :: Monad m => m Bool -> m () -> m ()
whenM mb act = mb >>= \b -> Monad.when b act

-- | Create Sink arguments for LSM
mkLSMSinkArgs ::
  IOLike m =>
  -- | The filepath for the LSM database
  FilePath ->
  -- | The filepath to the snapshot to be created, so @.../.../ledger/<slotno>[_<suffix>]@.
  DiskSnapshot ->
  -- | Usually 'ioHasFS'
  SomeHasFS m ->
  -- | Usually 'stdMkBlockIOFS'
  (FilePath -> WithTempRegistry () m (SomeHasFSAndBlockIO m)) ->
  -- | Usually 'newStdGen'
  (m StdGen) ->
  m (SinkArgs m LSM blk)
mkLSMSinkArgs (splitFileName -> (lsmDbParentPath, lsmDbPath)) ds snapFs mkBlockIOFS mkGen = do
  shfsbio@(SomeHasFSAndBlockIO hasFS blockIO) <-
    -- The Sink args will be created in the alloc step of a bracket so we do the
    -- 'runWithTempRegistry' here as the resource will be closed by the outer
    -- bracket anyways.
    runWithTempRegistry $ (\x -> (x, ())) <$> mkBlockIOFS lsmDbParentPath
  let lsmDbPath' = mkFsPath [lsmDbPath]
  removeDirectoryRecursive hasFS lsmDbPath'
  createDirectory hasFS lsmDbPath'
  salt <- fst . genWord64 <$> mkGen
  session <- LSM.newSession nullTracer hasFS blockIO salt lsmDbPath'
  pure (SinkLSM 1000 snapFs shfsbio ds session (pure ()) (pure ()))
