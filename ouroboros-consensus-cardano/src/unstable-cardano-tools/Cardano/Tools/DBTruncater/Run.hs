{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Tools.DBTruncater.Run (truncate) where

import Cardano.Slotting.Slot (WithOrigin (..))
import Cardano.Tools.DBAnalyser.HasAnalysis
import Cardano.Tools.DBTruncater.Types
import Cardano.Tools.LeiosDb (requireLeiosDbFile)
import Control.Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Control.ResourceRegistry (withRegistry)
import Control.Tracer
import Data.Foldable (asum)
import Data.Functor ((<&>))
import Data.Functor.Identity
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.Node as Node
import Ouroboros.Consensus.Node.InitStorage as Node
import Ouroboros.Consensus.Storage.Common
import Ouroboros.Consensus.Storage.ImmutableDB
  ( ImmutableDB
  , Iterator
  , IteratorResult (..)
  , Tip (..)
  )
import qualified Ouroboros.Consensus.Storage.ImmutableDB as ImmutableDB
import Ouroboros.Consensus.Storage.ImmutableDB.Impl
import Ouroboros.Consensus.Storage.LeiosDB.Impl.SQLite.Maintenance (deleteEbsFrom)
import Ouroboros.Consensus.Storage.LeiosDB.Impl.SQLite.Tooling
  ( vacuumLeiosDb
  , withExistingLeiosDbFile
  )
import Ouroboros.Consensus.Util.Args
import Ouroboros.Consensus.Util.IOLike
import qualified System.FilePath as FilePath
import System.IO
import Prelude hiding (truncate)

truncate ::
  forall block.
  (Node.RunNode block, HasProtocolInfo block) =>
  DBTruncaterConfig ->
  Args block ->
  IO ()
truncate DBTruncaterConfig{dbDir, truncateAfter, verbose, leios} args = do
  -- Check the files before the ImmutableDB truncation, so a missing LeiosDb
  -- fails before the tool deletes any block.
  mLeiosDbPaths <-
    if not leios
      then pure Nothing
      else do
        let volLeiosDBFile = dbDir FilePath.</> "leios.vol.db"
            immLeiosDBFile = dbDir FilePath.</> "leios.imm.db"
        requireLeiosDbFile volLeiosDBFile
        requireLeiosDbFile immLeiosDBFile
        pure . Just $ (volLeiosDBFile, immLeiosDBFile)
  withRegistry $ \registry -> do
    lock <- mkLock
    immutableDBTracer <- mkVerboseTracer lock verbose
    ProtocolInfo
      { pInfoConfig = config
      } <-
      mkProtocolInfo args
    let
      fs = Node.stdMkChainDbHasFS dbDir (RelativeMountPoint "immutable")
      chunkInfo = Node.nodeImmutableDbChunkInfo (configStorage config)
      immutableDBArgs :: Complete ImmutableDbArgs IO block
      immutableDBArgs =
        (ImmutableDB.defaultArgs @IO)
          { immTracer = immutableDBTracer
          , immRegistry = registry
          , immCheckIntegrity = nodeCheckIntegrity (configStorage config)
          , immCodecConfig = configCodec config
          , immChunkInfo = chunkInfo
          , immHasFS = fs
          }

    withDB immutableDBArgs $ \(immutableDB, internal) -> do
      tip <- atomically $ ImmutableDB.getTip immutableDB
      let truncationBeyondTip = case truncateAfter of
            TruncateAfterSlot slotNo -> (tipSlotNo <$> tip) <= NotOrigin slotNo
            TruncateAfterBlock bno -> (tipBlockNo <$> tip) <= NotOrigin bno
      if truncationBeyondTip
        then putStrLn $ "Nothing to truncate, tip stays at " <> show tip
        else do
          mLastHdr :: Maybe (Header block) <- case truncateAfter of
            TruncateAfterSlot slotNo ->
              runMaybeT $
                asum $
                  [slotNo, slotNo - 1 .. 0] <&> \s -> do
                    pt <- RealPoint s <$> MaybeT (getHashForSlot internal s)
                    lift $ ImmutableDB.getKnownBlockComponent immutableDB GetHeader pt
            TruncateAfterBlock bno -> do
              -- At the moment, we're just running a linear search with streamAll to
              -- find the correct block to truncate from, but we could in theory do this
              -- more quickly by binary searching the chunks of the ImmutableDB.
              iterator <- ImmutableDB.streamAll immutableDB registry GetHeader
              findLast ((<= bno) . blockNo) iterator

          case ImmutableDB.headerToTip <$> mLastHdr of
            Nothing -> fail "Couldn't find a point to truncate to!"
            Just newTip -> do
              putStrLn $
                mconcat
                  [ "Truncating the ImmutableDB using the following block as the "
                  , "new tip:\n"
                  , "  "
                  , show newTip
                  ]
              deleteAfter internal (At newTip)
              -- Truncate the LeiosDb after the ImmutableDB. The other order
              -- can leave a cert-RB whose EB is gone.
              forM_ mLeiosDbPaths $ \(volLeiosDbPath, immLeiosDbPath) ->
                (`onException` hPutStrLn stderr (leiosDbCutFailed newTip)) $ do
                  -- Truncate both the volatile and the immutable LeiosDB
                  -- partitions, even though the volatile one likely does not
                  -- need truncation.
                  truncateLeiosDbFile volLeiosDbPath (tipSlotNo newTip)
                  truncateLeiosDbFile immLeiosDbPath (tipSlotNo newTip)
 where
  truncateLeiosDbFile path slot = do
    void $ withExistingLeiosDbFile path (`deleteEbsFrom` succ slot)
    vacuumLeiosDb path

leiosDbCutFailed :: Tip blk -> String
leiosDbCutFailed newTip =
  mconcat
    [ "The ImmutableDB is truncated to slot "
    , slot
    , ". The LeiosDb cut did not complete, so the LeiosDb still holds the EBs "
    , "announced after that slot. Nothing on the truncated chain reads them, "
    , "so you can leave them. To remove them, re-run with a "
    , "--truncate-after-slot below "
    , slot
    , ": a re-run at "
    , slot
    , " reports \"Nothing to truncate\" and changes nothing."
    ]
 where
  slot = show (tipSlotNo newTip)

-- | Given a predicate, and an iterator, find the last item for which
-- the predicate passes.
findLast :: Monad m => (a -> Bool) -> Iterator m blk a -> m (Maybe a)
findLast p iter =
  go Nothing
 where
  go acc =
    ImmutableDB.iteratorNext iter >>= \case
      IteratorExhausted -> do
        ImmutableDB.iteratorClose iter
        pure acc
      IteratorResult a -> do
        if p a then go (Just a) else pure acc

mkLock :: MonadMVar m => m (StrictMVar m ())
mkLock = newMVar ()

mkVerboseTracer :: Show a => StrictMVar IO () -> Bool -> IO (Tracer IO a)
mkVerboseTracer _ False = pure mempty
mkVerboseTracer lock True = do
  startTime <- getMonotonicTime
  pure $ mkTracer $ \ev -> do
    bracket_ (takeMVar lock) (putMVar lock ()) $ do
      traceTime <- getMonotonicTime
      let diff = diffTime traceTime startTime
      hPutStrLn stderr $ concat ["[", show diff, "] ", show ev]
      hFlush stderr

withDB ::
  (Node.RunNode block, IOLike m) =>
  ImmutableDbArgs Identity m block ->
  ((ImmutableDB m block, Internal m block) -> m a) ->
  m a
withDB immutableDBArgs =
  bracket (ImmutableDB.openDBInternal immutableDBArgs) (ImmutableDB.closeDB . fst)
