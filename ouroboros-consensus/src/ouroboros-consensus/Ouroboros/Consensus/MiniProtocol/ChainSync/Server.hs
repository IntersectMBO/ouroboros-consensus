{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

module Ouroboros.Consensus.MiniProtocol.ChainSync.Server
  ( Tip
  , chainSyncBlockServerFollower
  , chainSyncBlocksServer
  , chainSyncHeaderServerFollower
  , chainSyncHeadersServer

    -- * Certified endorser blocks
  , inlineCertifiedEbTxs
  , CertRbWithoutEbTxs (..)
  , CertRbWithoutEbTxsReason (..)

    -- * Trace events
  , BlockingType (..)
  , TraceChainSyncServerEvent (..)

    -- * Low-level API
  , chainSyncServerForFollower
  ) where

import Cardano.Ledger.Binary (DecoderError (..))
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Write as CBOR
import Control.ResourceRegistry (ResourceRegistry)
import Control.Tracer
import qualified Data.ByteString.Lazy as Lazy
import qualified Data.Text as Text
import Data.Typeable (Typeable)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement (..), LeiosProtocol (..))
import Ouroboros.Consensus.Leios.Types (LeiosPoint (..))
import Ouroboros.Consensus.Storage.ChainDB.API
  ( BlockComponent (GetHeader)
  , ChainDB
  , Follower
  , WithPoint (..)
  , getSerialisedBlockWithPoint
  , getSerialisedHeaderWithPoint
  )
import qualified Ouroboros.Consensus.Storage.ChainDB.API as ChainDB
import Ouroboros.Consensus.Storage.LeiosDB.API (LookupEndorserBlock)
import Ouroboros.Consensus.Storage.Serialisation
import Ouroboros.Consensus.Util.Enclose
  ( Enclosing
  , Enclosing' (..)
  , pattern FallingEdge
  )
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.Block
  ( ChainUpdate (..)
  , Serialised (..)
  , Tip (..)
  )
import Ouroboros.Network.Protocol.ChainSync.Server

chainSyncHeaderServerFollower ::
  ChainDB m blk ->
  ChainDB.ChainType ->
  ResourceRegistry m ->
  m (Follower m blk (WithPoint blk (SerialisedHeader blk)))
chainSyncHeaderServerFollower chainDB chainType registry =
  ChainDB.newFollower chainDB registry chainType getSerialisedHeaderWithPoint

-- | A follower for 'chainSyncBlocksServer'. Each block comes with its header,
-- so the server can read the header without decoding the block.
chainSyncBlockServerFollower ::
  ChainDB m blk ->
  ResourceRegistry m ->
  m (Follower m blk (WithPoint blk (Header blk, Serialised blk)))
chainSyncBlockServerFollower chainDB registry =
  ChainDB.newFollower chainDB registry ChainDB.SelectedChain $
    (\hdr (WithPoint blk pt) -> WithPoint (hdr, blk) pt)
      <$> GetHeader
      <*> getSerialisedBlockWithPoint

-- | Chain Sync Server for block headers for a given a 'ChainDB'.
--
-- The node-to-node protocol uses the chain sync mini-protocol with chain
-- headers (and fetches blocks separately with the block fetch mini-protocol).
chainSyncHeadersServer ::
  forall m blk.
  ( IOLike m
  , HasHeader (Header blk)
  ) =>
  Tracer m (TraceChainSyncServerEvent blk) ->
  ChainDB m blk ->
  Follower m blk (WithPoint blk (SerialisedHeader blk)) ->
  ChainSyncServer (SerialisedHeader blk) (Point blk) (Tip blk) m ()
chainSyncHeadersServer tracer chainDB flr =
  chainSyncServerForFollower tracer (ChainDB.getCurrentTip chainDB) (\_ _ -> pure) flr

-- | Chain Sync Server for blocks for a given 'ChainDB'.
--
-- The local node-to-client protocol uses the chain sync mini-protocol with
-- chains of full blocks (rather than a header \/ body split).
--
-- Each block is sent as 'inlineCertifiedEbTxs' prepares it, which says what is
-- sent and when it throws.
chainSyncBlocksServer ::
  forall m blk.
  ( IOLike m
  , BlockSupportsProtocol blk
  , BlockSupportsLeios blk
  , DecodeDisk blk (Lazy.ByteString -> Either DecoderError blk)
  , EncodeDisk blk blk
  ) =>
  Tracer m (TraceChainSyncServerEvent blk) ->
  ChainDB m blk ->
  BlockConfig blk ->
  CodecConfig blk ->
  -- | Looks up the endorser block a CertRB certifies.
  LookupEndorserBlock m ->
  Follower m blk (WithPoint blk (Header blk, Serialised blk)) ->
  ChainSyncServer (Serialised blk) (Point blk) (Tip blk) m ()
chainSyncBlocksServer tracer chainDB bcfg ccfg lookupEb =
  chainSyncServerForFollower
    tracer
    (ChainDB.getCurrentTip chainDB)
    (\prev pt (hdr, stored) -> inlineCertifiedEbTxs bcfg ccfg getHeaderAt lookupEb prev pt hdr stored)
 where
  getHeaderAt = ChainDB.getBlockComponent chainDB GetHeader

{-------------------------------------------------------------------------------
  Certified endorser blocks
-------------------------------------------------------------------------------}

-- | Prepare a stored block for the node-to-client chain sync server.
--
-- A block that certifies an endorser block is sent with the endorser block's
-- transactions in its body. All other blocks are sent as stored.
--
-- A CertRB certifies the endorser block its predecessor announced, so this
-- reads the predecessor's header, at the point the server sent before the
-- CertRB: the last block it sent, or the point it rolled back to.
--
-- Throws 'CertRbWithoutEbTxs' if the transactions cannot be added. This only
-- drops the client; it does not stop the node.
inlineCertifiedEbTxs ::
  forall m blk.
  ( MonadThrow m
  , BlockSupportsProtocol blk
  , BlockSupportsLeios blk
  , DecodeDisk blk (Lazy.ByteString -> Either DecoderError blk)
  , EncodeDisk blk blk
  ) =>
  BlockConfig blk ->
  CodecConfig blk ->
  -- | Looks up a header. 'Nothing' means it is not found.
  (RealPoint blk -> m (Maybe (Header blk))) ->
  -- | Looks up the endorser block a CertRB certifies.
  LookupEndorserBlock m ->
  -- | The point of the block before this one.
  Point blk ->
  -- | The point of this block.
  Point blk ->
  Header blk ->
  Serialised blk ->
  m (Serialised blk)
inlineCertifiedEbTxs bcfg ccfg getHeaderAt lookupEb prev pt hdr stored
  | not (containsLeiosCert bcfg hdr) = pure stored
  | otherwise = do
      prevHdr <- withOrigin (pure Nothing) getHeaderAt (pointToWithOriginRealPoint prev)
      announced <- maybe (failWith NoAnnouncement) pure (announcedEb bcfg =<< prevHdr)
      blk <- either (failWith . Undecodable) pure (decodeStored stored)
      -- TODO: the LeiosDB uses only the slot to pick where to look for the EB.
      -- If the node switches forks just before this lookup, it can look in the
      -- wrong place, not find the EB, and disconnect the client with
      -- 'EbNotFound'. Fix: make the LeiosDB also check the volatile part.
      eb <- lookupEb announced >>= maybe (failWith (EbNotFound announced)) pure
      certRb <- either (failWith . EbTxsNotInlined) pure (inlineEndorserBlockTxs eb blk)
      pure . Serialised . CBOR.toLazyByteString $ encodeDisk ccfg certRb
 where
  failWith :: CertRbWithoutEbTxsReason -> m a
  failWith = throwIO . CertRbWithoutEbTxs pt

  decodeStored :: Serialised blk -> Either DecoderError blk
  decodeStored (Serialised bytes) =
    case CBOR.deserialiseFromBytes (decodeDisk ccfg) bytes of
      Left err -> Left $ DecoderErrorDeserialiseFailure label err
      Right (trailing, mkBlk)
        | Lazy.null trailing -> mkBlk bytes
        | otherwise -> Left $ DecoderErrorLeftover label (Lazy.toStrict trailing)
   where
    label = Text.pack "Block"

-- | Whether the block of this header contains a Leios certificate.
containsLeiosCert :: forall blk. BlockSupportsProtocol blk => BlockConfig blk -> Header blk -> Bool
containsLeiosCert bcfg = getContainsLeiosCert (Proxy @(BlockProtocol blk)) . validateView bcfg

-- | The endorser block a header announces, if any.
announcedEb ::
  forall blk. BlockSupportsProtocol blk => BlockConfig blk -> Header blk -> Maybe LeiosPoint
announcedEb bcfg hdr =
  MkLeiosPoint (blockSlot hdr) . announcementEbHash
    <$> getLeiosAnnouncement (Proxy @(BlockProtocol blk)) (validateView bcfg hdr)

-- | Thrown by 'inlineCertifiedEbTxs' when it cannot add the endorser block's
-- transactions to a CertRB. Holds the CertRB's point and the reason.
data CertRbWithoutEbTxs blk = CertRbWithoutEbTxs
  { certRbPoint :: !(Point blk)
  , certRbReason :: !CertRbWithoutEbTxsReason
  }

deriving instance StandardHash blk => Show (CertRbWithoutEbTxs blk)

instance (StandardHash blk, Typeable blk) => Exception (CertRbWithoutEbTxs blk)

-- | Reason for a 'CertRbWithoutEbTxs'.
data CertRbWithoutEbTxsReason
  = -- | The block before the CertRB announced no endorser block, or its header
    -- was not found.
    NoAnnouncement
  | -- | The endorser block the CertRB certifies was not found. See the TODO in
    -- 'inlineCertifiedEbTxs'.
    EbNotFound !LeiosPoint
  | -- | The stored CertRB does not decode.
    Undecodable !DecoderError
  | -- | The endorser block's transactions could not be added to the CertRB
    -- ('inlineEndorserBlockTxs' failed).
    EbTxsNotInlined !DecoderError
  deriving (Show, Eq)

-- | A chain sync server.
--
-- This is a version of
-- 'Ouroboros.Network.Protocol.ChainSync.Examples.chainSyncServerExample' that
-- uses an action to get the current 'Tip' and a 'Follower' instead of
-- 'Ourboros.Network.ChainProducerState.ChainProducerState'.
--
-- All the hard work is done by the 'Follower's provided by the 'ChainDB'.
--
-- Each block is prepared before it is sent. The preparation gets the point sent
-- before the block (the last block sent, or the point rolled back to) and the
-- block's own point. A follower moved by an intersection always rolls back
-- next, so that point is always the block's predecessor.
chainSyncServerForFollower ::
  forall m blk b c.
  IOLike m =>
  Tracer m (TraceChainSyncServerEvent blk) ->
  STM m (Tip blk) ->
  -- | Prepares a block, given the point before it and its own point.
  (Point blk -> Point blk -> b -> m c) ->
  Follower m blk (WithPoint blk b) ->
  ChainSyncServer c (Point blk) (Tip blk) m ()
chainSyncServerForFollower tracer getCurrentTip prepare flr =
  idle' GenesisPoint
 where
  idle :: Point blk -> ServerStIdle c (Point blk) (Tip blk) m ()
  idle prev =
    ServerStIdle
      { recvMsgRequestNext = handleRequestNext prev
      , recvMsgFindIntersect = handleFindIntersect prev
      , recvMsgDoneClient = pure ()
      }

  idle' :: Point blk -> ChainSyncServer c (Point blk) (Tip blk) m ()
  idle' = ChainSyncServer . return . idle

  handleRequestNext ::
    Point blk ->
    m
      ( Either
          (ServerStNext c (Point blk) (Tip blk) m ())
          (m (ServerStNext c (Point blk) (Tip blk) m ()))
      )
  handleRequestNext prev =
    ChainDB.followerInstruction flr >>= \case
      Just update -> do
        tip <- atomically getCurrentTip
        let mkTraceEvent =
              TraceChainSyncServerUpdate tip (point <$> update) NonBlocking
        traceWith tracer $ mkTraceEvent RisingEdge
        Left <$> sendNext prev mkTraceEvent tip update
      Nothing -> return $ Right $ do
        -- Follower is at the head, we have to block and wait for the chain to
        -- change.
        update <- ChainDB.followerInstructionBlocking flr
        tip <- atomically getCurrentTip
        let mkTraceEvent =
              TraceChainSyncServerUpdate tip (point <$> update) Blocking
        traceWith tracer $ mkTraceEvent RisingEdge
        sendNext prev mkTraceEvent tip update

  sendNext ::
    Point blk ->
    (Enclosing -> TraceChainSyncServerEvent blk) ->
    Tip blk ->
    ChainUpdate blk (WithPoint blk b) ->
    m (ServerStNext c (Point blk) (Tip blk) m ())
  sendNext prev mkTraceEvent tip = \case
    AddBlock (WithPoint b pt) -> do
      c <- prepare prev pt b
      pure $ SendMsgRollForward c tip (traceThenIdle pt)
    RollBack pt -> pure $ SendMsgRollBackward pt tip (traceThenIdle pt)
   where
    traceThenIdle pt = ChainSyncServer $ do
      traceWith tracer $ mkTraceEvent FallingEdge
      return (idle pt)

  handleFindIntersect ::
    Point blk ->
    [Point blk] ->
    m (ServerStIntersect c (Point blk) (Tip blk) m ())
  handleFindIntersect prev points = do
    -- TODO guard number of points
    changed <- ChainDB.followerForward flr points
    tip <- atomically getCurrentTip
    case changed of
      Just pt -> return $ SendMsgIntersectFound pt tip (idle' pt)
      Nothing -> return $ SendMsgIntersectNotFound tip (idle' prev)

{-------------------------------------------------------------------------------
  Trace events
-------------------------------------------------------------------------------}

-- | Events traced by the Chain Sync Server.
data TraceChainSyncServerEvent blk
  = -- | Send a 'ChainUpdate' message.
    TraceChainSyncServerUpdate
      -- | Tip of the currently selected chain.
      (Tip blk)
      -- | The whole headers/blocks in the traced 'ChainUpdate' are substituted
      -- with their corresponding 'Point'.
      (ChainUpdate blk (Point blk))
      BlockingType
      Enclosing
  deriving (Eq, Show)

-- | Whether reading a ChainSync server update instruction was blocking or
-- non-blocking.
data BlockingType = Blocking | NonBlocking
  deriving (Eq, Ord, Show)
