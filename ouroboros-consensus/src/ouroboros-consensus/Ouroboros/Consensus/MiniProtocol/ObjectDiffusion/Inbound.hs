{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.Inbound
  ( objectDiffusionInbound
  , TraceObjectDiffusionInbound (..)
  , ObjectDiffusionInboundError (..)
  , NumObjectsProcessed (..)
  ) where

import Cardano.Network.NodeToNode.Version (NodeToNodeVersion)
import Cardano.Prelude (catMaybes, (&))
import Control.Concurrent.Class.MonadSTM.Strict.TVar.Checked
import Control.Exception (assert)
import Control.Monad (when)
import Control.Monad.Class.MonadSTM
import Control.Monad.Class.MonadThrow
import Control.Tracer (Tracer, traceWith)
import Data.Data (Typeable)
import Data.Foldable as Foldable (foldl', toList)
import Data.Functor (($>))
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence.Strict (StrictSeq)
import Data.Sequence.Strict qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Generics (Generic)
import Network.TypedProtocol.Core (N (Z), Nat (..), natToInt)
import NoThunks.Class (NoThunks (..))
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.Inbound.State
  ( ObjectDiffusionInboundStateView (odisvSetNextOutstandingObjectId, odisvSignalCaughtUp)
  )
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.API
import Ouroboros.Consensus.Util.NormalForm.Invariant (noThunksInvariant)
import Ouroboros.Network.ControlMessage
import Ouroboros.Network.Protocol.ObjectDiffusion.Inbound
import Ouroboros.Network.Protocol.ObjectDiffusion.Type

-- Note: This module is inspired from TxSubmission inbound side.

newtype NumObjectsProcessed
  = NumObjectsProcessed
  { getNumObjectsProcessed :: Word64
  }
  deriving (Eq, Show)

data TraceObjectDiffusionInbound objectId object
  = -- | Number of objects just about to be inserted.
    TraceObjectDiffusionInboundCollectedObjects Int
  | -- | Just processed object pass/fail breakdown.
    TraceObjectDiffusionInboundAddedObjects NumObjectsProcessed
  | -- | Received a 'ControlMessage' from the outbound peer governor, and about
    -- to act on it.
    TraceObjectDiffusionInboundRecvControlMessage ControlMessage
  | TraceObjectDiffusionInboundCanRequestMoreObjects Int
  | TraceObjectDiffusionInboundCannotRequestMoreObjects Int
  | -- | The server's bounded wait expired without new object IDs, returning
    -- agency to the client.
    TraceObjectDiffusionInboundServerIdle
  | -- | The next object in the peer's FIFO cannot be requested until local
    -- validation state advances.
    TraceObjectDiffusionInboundBlocked objectId
  | -- | Local validation state advanced far enough to resume at the blocked
    -- object.
    TraceObjectDiffusionInboundUnblocked objectId
  | TraceObjectDiffusionInboundStartedIdling
  | TraceObjectDiffusionInboundStoppedIdling
  deriving (Eq, Show)

data ObjectDiffusionInboundError objectId object
  = ProtocolErrorObjectsDifferentThanRequested (Set objectId) (Set objectId)
  | ProtocolErrorObjectIdsNotRequested Int Int
  | ProtocolErrorObjectIdsAlreadyKnown (Set objectId)
  | ProtocolErrorObjectIdsDuplicate (Map objectId Int)
  deriving Show

instance
  (Show objectId, Typeable object, Typeable objectId) =>
  Exception (ObjectDiffusionInboundError objectId object)
  where
  displayException (ProtocolErrorObjectsDifferentThanRequested reqButNotRecvd recvButNotReq) =
    "The peer replied with different objects than those we asked for: "
      ++ "requested but didn't receive "
      ++ show reqButNotRecvd
      ++ "; received but didn't requested "
      ++ show recvButNotReq
  displayException (ProtocolErrorObjectIdsNotRequested expected actual) =
    "The peer replied with more objectIds than we asked for: expected "
      ++ show expected
      ++ " , received "
      ++ show actual
  displayException (ProtocolErrorObjectIdsAlreadyKnown offenders) =
    "The peer replied with some objectIds that it has already sent us previously: "
      ++ show offenders
  displayException (ProtocolErrorObjectIdsDuplicate offenders) =
    "The peer replied with a batch of objectIds containing duplicates: "
      ++ show offenders

-- | Information maintained internally in the 'objectDiffusionInbound'
-- implementation.
data InboundSt objectId object = InboundSt
  { numIdsInFlight :: !NumObjectIdsReq
  -- ^ The number of object identifiers that we have requested but
  -- which have not yet been replied to. We need to track this to keep
  -- our requests within the limit on the 'outstandingFifo' size.
  , outstandingFifo :: !(StrictSeq objectId)
  -- ^ This mirrors the queue of objects that the outbound peer has available
  -- for us. Objects are kept in the order in which the outbound peer
  -- advertised them to us. This is the same order in which we submit them to
  -- the objectPool. It is also the order we acknowledge them.
  , canRequestNext :: !(Set objectId)
  -- ^ The objectIds that we can request. These are a subset of the
  -- 'outstandingFifo' that we have not yet requested or not have in the pool
  -- already. The set itself is unordered, so the scheduler projects it back
  -- onto the FIFO before selecting a requestable prefix.
  , pendingObjects :: !(Map objectId (Maybe object))
  -- ^ Objects we have successfully downloaded (or decided intentionally to
  -- skip download) but have not yet added to the objectPool or acknowledged.
  --
  -- Object IDs in this 'Map' are mapped to 'Nothing' if we notice that they are
  -- already in the objectPool or too old to validate. That way we can skip
  -- requesting them from the outbound peer, but still acknowledge them when the
  -- time comes.
  , numToAckOnNextReq :: !NumObjectIdsAck
  -- ^ The number of objects we can acknowledge on our next request
  -- for more object IDs. Their corresponding IDs have already been removed
  -- from 'outstandingFifo'.
  }
  deriving stock (Show, Generic)
  deriving anyclass NoThunks

initialInboundSt :: InboundSt objectId object
initialInboundSt = InboundSt 0 Seq.empty Set.empty Map.empty 0

-- | The result of scanning the unrequested entries of the 'outstandingFifo' in
-- FIFO order: the longest prefix of object IDs that can currently be
-- requested, together with the object ID (if any) that stopped the scan.
data RequestablePrefix objectId = RequestablePrefix
  { selectedObjectIds :: ![objectId]
  -- ^ The object IDs to request next, in FIFO order, truncated to at most
  -- @maxNumObjectsToReq@ entries. May be empty.
  , blockedAtObjectId :: !(Maybe objectId)
  -- ^ The first unrequested object ID in the FIFO that is not yet requestable
  -- because local validation state has not advanced far enough
  -- ('ObjectIdTooNew'). 'Nothing' if the scan reached the end of the FIFO
  -- without being blocked. When this is 'Just', we must not request more IDs
  -- from the peer, since a later FIFO entry is already known to be blocked.
  }

-- | The outcome of 'selectObjectsToRequest', which inspects the unrequested
-- entries of the 'outstandingFifo' in FIFO order.
data RequestSelection objectId
  = -- | No unrequested object ID was too old; this is the 'RequestablePrefix'
    -- found, which may be empty and may end at a blocked object ID.
    RequestSelection !(RequestablePrefix objectId)
  | -- | The given object ID is too old to be requested (it was either too old
    -- when advertised, or became so while we waited). This is not a protocol
    -- violation: the caller must skip its download (see 'skipTooOldObject')
    -- and select again.
    RequestSelectionTooOld !objectId

objectDiffusionInbound ::
  forall objectId object m.
  ( Ord objectId
  , Show objectId
  , Typeable objectId
  , Typeable object
  , NoThunks objectId
  , NoThunks object
  , MonadSTM m
  , MonadThrow m
  ) =>
  Tracer m (TraceObjectDiffusionInbound objectId object) ->
  -- | Maximum values for outstanding FIFO length, number of IDs to request,
  -- and number of objects to request
  (NumObjectsUnacknowledged, NumObjectIdsReq, NumObjectsReq) ->
  ObjectPoolWriter objectId object m ->
  NodeToNodeVersion ->
  ControlMessageSTM m ->
  ObjectDiffusionInboundStateView objectId m ->
  ObjectDiffusionInboundPipelined objectId object m ()
objectDiffusionInbound
  tracer
  (maxFifoLength, maxNumIdsToReq, maxNumObjectsToReq)
  ObjectPoolWriter{..}
  _version
  controlMessageSTM
  stateView =
    ObjectDiffusionInboundPipelined $!
      checkState initialInboundSt & go Zero
   where
    -- set the 'outstandingFifo' in an 'InboundSt' to an extension of the
    -- current 'outstandingFifo'. structure updates of `outstandingFifo` into
    -- first enqueuing at the rear and then dequeuing at the front. use
    -- `setOutstandingFifoExtension` for the former and
    -- `setOutstandingFifoSuffix` for the latter. do not set `outstandingFifo`
    -- directly, via record update for example.
    setOutstandingFifoExtension ::
      StrictSeq objectId -> InboundSt objectId object -> InboundSt objectId object
    setOutstandingFifoExtension outstandingFifo !st = st{outstandingFifo = outstandingFifo}

    -- set the 'outstandingFifo' in an 'InboundSt' to a suffix of the current
    -- 'outstandingFifo' and publish the next outstanding object id. structure
    -- updates of `outstandingFifo` into first enqueuing at the rear and then
    -- dequeuing at the front. use `setOutstandingFifoExtension` for the former
    -- and `setOutstandingFifoSuffix` for the latter. do not set
    -- `outstandingFifo` directly, via record update for example.
    setOutstandingFifoSuffix ::
      StrictSeq objectId -> InboundSt objectId object -> m (InboundSt objectId object)
    setOutstandingFifoSuffix outstandingFifoNew !st@(InboundSt{outstandingFifo = outstandingFifoOld}) =
      ( case (outstandingFifoNew, outstandingFifoOld) of
          (nextOutstandingObjectId Seq.:<| _, _) -> odisvSetNextOutstandingObjectId stateView nextOutstandingObjectId
          (Seq.Empty, _ Seq.:|> nextOutstandingObjectId) -> odisvSetNextOutstandingObjectId stateView nextOutstandingObjectId
          -- this function is never called with the current 'outstandingFifo' empty as far as i know.
          (Seq.Empty, Seq.Empty) -> assert False (pure ())
      )
        $> st{outstandingFifo = outstandingFifoNew}

    -- Scans the unrequested IDs of the 'outstandingFifo' in FIFO order and
    -- classifies each one using the pool's 'opwObjectIdRequestability':
    --
    -- - 'ObjectIdRequestable': add it to the requestable prefix and continue.
    --
    -- - 'ObjectIdTooNew': stop scanning and return the prefix gathered so far,
    --   recording this ID as the one we are blocked at.
    --
    -- - 'ObjectIdTooOld': short-circuit the whole selection with
    --   'RequestSelectionTooOld', discarding any prefix gathered so far. The
    --   callers ('go' and 'waitForRequestableObject') react by calling
    --   'skipTooOldObject', which marks the object as skipped (so it is
    --   pre-acknowledged without being downloaded), acknowledges any
    --   now-complete FIFO prefix, and updates 'InboundSt' accordingly. They then
    --   resume the normal logic ('go') with that updated state, which re-runs
    --   this selection. Handling a too old ID before anything else is what
    --   guarantees we never request it, and that earlier requestable IDs are
    --   re-selected from the updated state rather than from a stale one.
    selectObjectsToRequest ::
      InboundSt objectId object ->
      STM m (RequestSelection objectId)
    selectObjectsToRequest !st = do
      objectIdRequestability <- opwObjectIdRequestability
      let unrequestedInFifo =
            filter
              (`Set.member` canRequestNext st)
              (toList (outstandingFifo st))
          finish requestablePrefix blockedId =
            RequestSelection $
              RequestablePrefix
                { selectedObjectIds =
                    take
                      (fromIntegral maxNumObjectsToReq)
                      (reverse requestablePrefix)
                , blockedAtObjectId = blockedId
                }
          select requestablePrefix = \case
            [] -> finish requestablePrefix Nothing
            objectId : objectIds -> case objectIdRequestability objectId of
              -- Abort the scan: the caller must skip this object and update its
              -- state before any further selection is attempted.
              ObjectIdTooOld -> RequestSelectionTooOld objectId
              ObjectIdRequestable -> select (objectId : requestablePrefix) objectIds
              -- Everything before this ID is still requestable; stop here.
              ObjectIdTooNew -> finish requestablePrefix (Just objectId)
      pure $ select [] unrequestedInFifo

    -- An ID may already be too old when advertised, or become so while we
    -- wait for a validation context. Neither is a protocol violation. Skip its
    -- download, but acknowledge it only when all earlier FIFO entries are done.
    skipTooOldObject :: InboundSt objectId object -> objectId -> m (InboundSt objectId object)
    skipTooOldObject !st objectId =
      let pendingObjects' = Map.insert objectId Nothing (pendingObjects st)
          (objectIdsToAck, outstandingFifo') =
            Seq.spanl
              ( \i -> case Map.lookup i pendingObjects' of
                  Just Nothing -> True
                  _ -> False
              )
              (outstandingFifo st)
       in setOutstandingFifoSuffix outstandingFifo' $
            st
              { canRequestNext = Set.delete objectId (canRequestNext st)
              , pendingObjects = Foldable.foldl' (flip Map.delete) pendingObjects' objectIdsToAck
              , numToAckOnNextReq = numToAckOnNextReq st + fromIntegral (Seq.length objectIdsToAck)
              }

    -- Computes how many new IDs we can request so that receiving all of them
    -- won't make 'outstandingFifo' exceed 'maxFifoLength'.
    numIdsToReq :: InboundSt objectId object -> NumObjectIdsReq
    numIdsToReq !st =
      maxNumIdsToReq
        `min` ( fromIntegral maxFifoLength
                  - (fromIntegral $ Seq.length $ outstandingFifo st)
                  - numIdsInFlight st
              )

    -- Updates 'InboundSt' with new object IDs and return the updated 'InboundSt'.
    --
    -- Collected object IDs that are already in the objectPool are pre-emptively
    -- acknowledged so that we don't need to bother requesting them from the
    -- outbound peer.
    preAcknowledge ::
      InboundSt objectId object ->
      (objectId -> Bool) ->
      [objectId] ->
      m (InboundSt objectId object)
    preAcknowledge !st _ collectedIds | null collectedIds = pure $! st
    preAcknowledge !st poolHasObject collectedIds =
      let
        -- Divide the collected IDs in two parts: those that are already in the
        -- objectPool and those that are not.
        (alreadyObtained, notYetObtained) =
          List.partition
            poolHasObject
            collectedIds

        -- The objects that we intentionally don't request, because they are
        -- already in the objectPool, will need to be acknowledged.
        -- So we extend 'pendingObjects' with those objects (so of course they
        -- have no corresponding reply).
        pendingObjects' =
          foldl'
            (\accMap objectId -> Map.insert objectId Nothing accMap)
            (pendingObjects st)
            alreadyObtained

        -- We initially extend 'outstandingFifo' with the all the collected IDs
        -- (to properly mirror the server state).
        outstandingFifo' = outstandingFifo st <> Seq.fromList collectedIds

        -- Now check if the update of 'pendingObjects' let us acknowledge a prefix
        -- of the 'outstandingFifo', as we do in 'goCollect' -> 'CollectObjects'.
        -- however, here we are careful not to delete downloaded objects
        -- that might not have been `opwAdd`ed yet.
        (objectIdsToAck, outstandingFifo'') =
          Seq.spanl
            ( \i -> case Map.lookup i pendingObjects' of
                Just Nothing -> True
                _ -> False
            )
            outstandingFifo'

        -- If so we can remove them from the 'pendingObjects' structure.
        --
        -- Note that unlike in TX-Submission, we made sure the outstanding FIFO
        -- couldn't have duplicate IDs, so we don't have to worry about re-adding
        -- the duplicate IDs to 'pendingObjects' for future acknowledgment.
        pendingObjects'' =
          Foldable.foldl'
            (flip Map.delete)
            pendingObjects'
            objectIdsToAck
       in
        setOutstandingFifoSuffix outstandingFifo''
          . setOutstandingFifoExtension outstandingFifo'
          $ st
            { canRequestNext = canRequestNext st <> Set.fromList notYetObtained
            , pendingObjects = pendingObjects''
            , numToAckOnNextReq =
                numToAckOnNextReq st
                  + fromIntegral (Seq.length objectIdsToAck)
            }

    go ::
      forall (n :: N).
      Nat n ->
      InboundSt objectId object ->
      InboundStIdle n objectId object m ()
    go n !st = WithEffect $ do
      -- Check whether we should continue engaging in the protocol.
      ctrlMsg <- atomically controlMessageSTM
      traceWith tracer $
        TraceObjectDiffusionInboundRecvControlMessage ctrlMsg
      case ctrlMsg of
        -- The peer selection governor is asking us to terminate the connection.
        Terminate ->
          pure $! terminateAfterDrain n
        -- Otherwise, we can continue the protocol normally.
        _continue -> do
          requestSelection <- atomically $ selectObjectsToRequest st
          case (requestSelection, n) of
            (RequestSelectionTooOld objectId, _) -> do
              !st' <- skipTooOldObject st objectId
              pure $! checkState st' & go n
            -- We didn't pipeline any requests, so there are no replies in flight
            -- (nothing to collect).
            (RequestSelection requestablePrefix, Zero)
              | not $ null $ selectedObjectIds $ requestablePrefix -> do
                  -- Do not request more IDs when we already know that a later
                  -- entry in the FIFO is blocked.
                  traceWith tracer $
                    TraceObjectDiffusionInboundCanRequestMoreObjects (natToInt n)
                  pure $!
                    checkState st
                      & if blockedAtObjectId requestablePrefix == Nothing
                        then goReqObjectsAndObjectIdsPipelined Zero requestablePrefix
                        else goReqObjectsPipelined Zero requestablePrefix
              | otherwise -> do
                  traceWith tracer $
                    TraceObjectDiffusionInboundCannotRequestMoreObjects (natToInt n)
                  case blockedAtObjectId requestablePrefix of
                    Just blockedId ->
                      waitForRequestableObject blockedId st
                    Nothing ->
                      -- There are no replies in flight and no more objects to
                      -- request, so request more IDs in a blocking call.
                      pure $! checkState st & goReqObjectIdsBlocking
            -- We have pipelined some requests, so there are replies in flight.
            (RequestSelection requestablePrefix, Succ n')
              | not $ null $ selectedObjectIds $ requestablePrefix -> do
                  -- Eagerly collect available replies, but keep requesting the
                  -- available object prefix rather than blocking on those replies.
                  traceWith tracer $
                    TraceObjectDiffusionInboundCanRequestMoreObjects (natToInt n)
                  let next =
                        if blockedAtObjectId requestablePrefix == Nothing
                          then goReqObjectsAndObjectIdsPipelined (Succ n') requestablePrefix
                          else goReqObjectsPipelined (Succ n') requestablePrefix
                  pure $!
                    CollectPipelined
                      (Just (checkState st & next))
                      (\collected -> checkState st & goCollect n' collected)
              | otherwise -> do
                  traceWith tracer $
                    TraceObjectDiffusionInboundCannotRequestMoreObjects (natToInt n)
                  -- Do not pipeline more ID requests here: doing so could fill
                  -- the pipeline without bound. Collecting also drains replies
                  -- before waiting at a locally blocked object ID.
                  pure $!
                    CollectPipelined
                      Nothing
                      (\collected -> checkState st & goCollect n' collected)

    waitForRequestableObject ::
      objectId ->
      InboundSt objectId object ->
      m (InboundStIdle 'Z objectId object m ())
    waitForRequestableObject blockedId !st = do
      traceWith tracer $ TraceObjectDiffusionInboundBlocked blockedId
      mRequestSelection <-
        timeoutWithControlMessage controlMessageSTM $ do
          requestSelection <- selectObjectsToRequest st
          case requestSelection of
            RequestSelectionTooOld{} -> pure requestSelection
            RequestSelection (RequestablePrefix selectedObjectIds _) -> do
              check $ not (null selectedObjectIds)
              pure requestSelection
      case mRequestSelection of
        Nothing -> do
          traceWith tracer $
            TraceObjectDiffusionInboundRecvControlMessage Terminate
          pure $! terminateAfterDrain Zero
        Just (RequestSelectionTooOld objectId) -> do
          !st' <- skipTooOldObject st objectId
          pure $! checkState st' & go Zero
        Just (RequestSelection requestablePrefix) -> do
          traceWith tracer $ TraceObjectDiffusionInboundUnblocked blockedId
          pure $!
            checkState st
              & if blockedAtObjectId requestablePrefix == Nothing
                then goReqObjectsAndObjectIdsPipelined Zero requestablePrefix
                else goReqObjectsPipelined Zero requestablePrefix

    goCollect ::
      forall (n :: N).
      Nat n ->
      Collect objectId object ->
      InboundSt objectId object ->
      InboundStIdle n objectId object m ()
    goCollect n collect !st = case collect of
      CollectObjectIds numIdsRequested collectedIds -> WithEffect $ do
        let numCollectedIds = length collectedIds
            collectedIdsMap = Map.fromListWith (+) [(x, 1 :: Int) | x <- collectedIds]

        -- Check they didn't send more than we asked for. We don't need to
        -- check for a minimum: the blocking case checks for non-zero
        -- elsewhere, and for the non-blocking case it is quite normal for
        -- them to send us none.
        when (numCollectedIds > fromIntegral numIdsRequested) $
          throwIO
            ( ProtocolErrorObjectIdsNotRequested @objectId @object
                (fromIntegral numIdsRequested)
                numCollectedIds
            )

        -- Check that the server didn't send duplicate IDs in its response
        when (Map.size collectedIdsMap /= numCollectedIds) $
          throwIO
            ( ProtocolErrorObjectIdsDuplicate @objectId @object $
                Map.filter (> 1) $
                  collectedIdsMap
            )

        -- Check that the server didn't send IDs that were already in the
        -- outstanding FIFO
        let alreadyKnownIds = Seq.filter (`Map.member` collectedIdsMap) (outstandingFifo st)
        when (not (null alreadyKnownIds)) $
          throwIO
            ( ProtocolErrorObjectIdsAlreadyKnown @objectId @object $
                Set.fromList (toList alreadyKnownIds)
            )

        -- We extend our outstanding FIFO with the newly received objectIds by
        -- calling 'preAcknowledge' which will also pre-emptively acknowledge the
        -- objectIds that we already have in the pool and thus don't need to
        -- request.
        let !st' = st{numIdsInFlight = numIdsInFlight st - numIdsRequested}
        poolHasObject <- atomically $ opwHasObject
        !st'' <- preAcknowledge st' poolHasObject collectedIds
        pure $! checkState st'' & go n
      CollectObjects requestedIds collectedObjects -> WithEffect $ do
        let requestedIdsSet = Set.fromList requestedIds
            obtainedIdsSet = Set.fromList (opwObjectId <$> collectedObjects)

        -- To start with we have to verify that the objects they have sent us are
        -- exactly the objects we asked for, not more, not less.
        when (requestedIdsSet /= obtainedIdsSet) $
          let reqButNotRecvd = requestedIdsSet `Set.difference` obtainedIdsSet
              recvButNotReq = obtainedIdsSet `Set.difference` requestedIdsSet
           in throwIO
                ( ProtocolErrorObjectsDifferentThanRequested @objectId @object
                    reqButNotRecvd
                    recvButNotReq
                )

        traceWith tracer $
          TraceObjectDiffusionInboundCollectedObjects (length collectedObjects)

        -- We update 'pendingObjects' with the newly obtained objects
        let pendingObjects' =
              foldl'
                (\accMap object -> Map.insert (opwObjectId object) (Just object) accMap)
                (pendingObjects st)
                collectedObjects

            -- We then find the longest prefix of 'outstandingFifo' for which we have
            -- all the corresponding IDs in 'pendingObjects'.
            -- We remove this prefix from 'outstandingFifo'.
            (objectIdsToAck, outstandingFifo') =
              Seq.spanl (`Map.member` pendingObjects') (outstandingFifo st)

            -- And also remove these entries from 'pendingObjects'.
            --
            -- Note that unlike in TX-Submission, we made sure the outstanding FIFO
            -- couldn't have duplicate IDs, so we don't have to worry about re-adding
            -- the duplicate IDs to 'pendingObjects' for future acknowledgment.
            pendingObjects'' =
              Foldable.foldl'
                (flip Map.delete)
                pendingObjects'
                objectIdsToAck

            -- These are the objects we need to submit to the object pool
            --
            -- Note that objects are submitted in the same order as the order of
            -- announcement, for consistency with TX-Submission, and for
            -- simplicity of implementation/acknowledgment. However this is not
            -- a strict requirement of the protocol, so we could consider
            -- changing this in the future if we wanted to (e.g. for
            -- optimizations reasons).
            objectsToAck =
              catMaybes $
                (((Map.!) pendingObjects') <$> toList objectIdsToAck)

        opwAddObjects objectsToAck
        traceWith tracer $
          TraceObjectDiffusionInboundAddedObjects
            (NumObjectsProcessed (fromIntegral $ length objectsToAck))

        !st' <-
          setOutstandingFifoSuffix
            outstandingFifo'
            ( st
                { pendingObjects = pendingObjects''
                , numToAckOnNextReq =
                    numToAckOnNextReq st
                      + fromIntegral (Seq.length objectIdsToAck)
                }
            )
        pure $! checkState st' & go n

    goReqObjectIdsBlocking ::
      InboundSt objectId object ->
      InboundStIdle 'Z objectId object m ()
    goReqObjectIdsBlocking !st =
      let numIdsToRequest = numIdsToReq st
          -- We should only request new object IDs in a blocking way if we have
          -- absolutely nothing else we can do.
          !st' =
            st
              { numToAckOnNextReq = 0
              , numIdsInFlight = numIdsToRequest
              }
       in assert
            ( numIdsInFlight st == 0
                && Seq.null (outstandingFifo st)
                && Set.null (canRequestNext st)
                && Map.null (pendingObjects st)
            )
            $ SendMsgRequestObjectIdsBlocking
              (numToAckOnNextReq st)
              numIdsToRequest
              ( do
                  odisvSignalCaughtUp stateView
                  traceWith tracer TraceObjectDiffusionInboundStartedIdling
              )
              ( \neCollectedIds ->
                  WithEffect $ do
                    -- The server supplied new object IDs, so the client is no
                    -- longer known to be caught up with this server.
                    traceWith tracer TraceObjectDiffusionInboundStoppedIdling
                    pure $
                      checkState st' & goCollect Zero (CollectObjectIds numIdsToRequest (NonEmpty.toList neCollectedIds))
              )
              ( WithEffect $ do
                  traceWith tracer TraceObjectDiffusionInboundServerIdle
                  -- The resulting state has no acknowledgements left to send
                  -- and no object-ID replies in flight: the server consumed
                  -- the acknowledgements carried by the blocking request, and
                  -- 'MsgServerIdle' completed that request without returning
                  -- any IDs.
                  pure $!
                    checkState
                      st'{numIdsInFlight = 0}
                      & go Zero
              )

    goReqObjectsPipelined ::
      forall (n :: N).
      Nat n ->
      RequestablePrefix objectId ->
      InboundSt objectId object ->
      InboundStIdle n objectId object m ()
    goReqObjectsPipelined n requestSelection !st =
      let toRequest = selectedObjectIds requestSelection
          !st' =
            st
              { canRequestNext =
                  foldl' (flip Set.delete) (canRequestNext st) toRequest
              }
       in SendMsgRequestObjectsPipelined
            toRequest
            (checkState st' & go (Succ n))

    goReqObjectsAndObjectIdsPipelined ::
      forall (n :: N).
      Nat n ->
      RequestablePrefix objectId ->
      InboundSt objectId object ->
      InboundStIdle n objectId object m ()
    goReqObjectsAndObjectIdsPipelined n requestSelection !st =
      let toRequest = selectedObjectIds requestSelection
          !st' =
            st
              { canRequestNext =
                  foldl' (flip Set.delete) (canRequestNext st) toRequest
              }
       in SendMsgRequestObjectsPipelined
            toRequest
            (checkState st' & goReqObjectIdsPipelined (Succ n))

    goReqObjectIdsPipelined ::
      forall (n :: N).
      Nat n ->
      InboundSt objectId object ->
      InboundStIdle n objectId object m ()
    goReqObjectIdsPipelined n !st =
      let numIdsToRequest = numIdsToReq st
       in if numIdsToRequest <= 0
            then checkState st & go n
            else
              let !st' =
                    st
                      { numIdsInFlight =
                          numIdsInFlight st
                            + numIdsToRequest
                      , numToAckOnNextReq = 0
                      }
               in SendMsgRequestObjectIdsPipelined
                    (numToAckOnNextReq st)
                    numIdsToRequest
                    (checkState st' & go (Succ n))

    -- Ignore all outstanding replies to messages we pipelined ("drain"), and then
    -- terminate.
    terminateAfterDrain ::
      Nat n -> InboundStIdle n objectId object m ()
    terminateAfterDrain = \case
      Zero -> SendMsgDone ()
      Succ n -> CollectPipelined Nothing $ \_ignoredMsg -> terminateAfterDrain n

-- | Helper to ensure that the `InboundSt` is free of unexpected thunks and
-- stays strict during the whole process
checkState :: NoThunks s => s -> s
checkState !st = checkInvariant (noThunksInvariant st) st
