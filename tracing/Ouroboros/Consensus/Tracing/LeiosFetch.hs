{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | How the node's LeiosFetch client's and server's events, and the LeiosFetch
-- messages it sends and receives, are logged.
--
-- The messages' fields follow the Leios prototype's, so that tools reading its
-- logs, like the Leios visualizer, read these too.
module Ouroboros.Consensus.Tracing.LeiosFetch () where

import Cardano.Crypto.Hash (hashToStringAsHex)
import Cardano.Logging
import Control.Exception (displayException)
import Control.Monad.Class.MonadTime.SI (DiffTime, Time (..))
import Data.Aeson (Object, Value (String), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Maybe.Strict (strictMaybeToMaybe)
import qualified Data.Text as Text
import Network.TypedProtocol.Codec (AnyMessage (..))
import Ouroboros.Consensus.Block (SlotNo (..))
import Ouroboros.Consensus.Leios.Types
  ( EndorserBlock
  , EndorserBlockHash
  , LeiosPoint (..)
  , LeiosTx (..)
  , hashSerialisedEndorserBlock
  , prettyLeiosPoint
  )
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.PeerPenalty as P
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Server (ExnLeiosInvalidRequest (..))
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type (LeiosFetch, Message (..))
import qualified Ouroboros.Consensus.Util.SparseBitmap as SparseBitmap
import Ouroboros.Network.Block (Serialised (..))

instance
  (LogFormatting peer, Show peer) =>
  LogFormatting (TraceLeiosFetchClientEvent peer)
  where
  forMachine dtal = \case
    TraceLeiosFetchClientBlockArrived peer point arrival ->
      mconcat
        [ "kind" .= String "BlockArrived"
        , "peer" .= forMachine dtal peer
        , pointFields point
        , arrivalFields arrival
        ]
    TraceLeiosFetchClientBlockTxSources point sources summary ->
      mconcat
        [ "kind" .= String "BlockTxSources"
        , pointFields point
        , "localFills" .= btsLocalFills sources
        , "mempool" .= btsMempool sources
        , "remaining" .= btsRemaining sources
        , foldMap cacheSummaryFields summary
        ]
    TraceLeiosFetchClientTxsArrived peer point arrival ->
      mconcat
        [ "kind" .= String "TxsArrived"
        , "peer" .= forMachine dtal peer
        , pointFields point
        , arrivalFields arrival
        ]
    TraceLeiosFetchClientBlockAcquired point age ->
      mconcat ["kind" .= String "BlockAcquired", pointFields point, "age" .= age]
    TraceLeiosFetchClientBlockTxsAcquired point age ->
      mconcat ["kind" .= String "BlockTxsAcquired", pointFields point, "age" .= age]
    TraceLeiosFetchClientClosureSummary point summary ->
      mconcat ["kind" .= String "ClosureSummary", pointFields point, summaryFields summary]
    TraceLeiosFetchClientPolicy peer invocation event ->
      mconcat ["peer" .= forMachine dtal peer, "invocation" .= invocation, routineFields event]
   where
    arrivalFields (MkFetchArrivalBytes invalid evicted good extra) =
      mconcat
        ["invalidBytes" .= invalid, "evictedBytes" .= evicted, "goodBytes" .= good, "extraBytes" .= extra]
    cacheSummaryFields summary =
      "txCache"
        .= Aeson.object
          [ "txsInEb" .= ibsTxsInEb summary
          , "acquired" .= ibsAcquired summary
          , "validated" .= ibsValidated summary
          , "txCount" .= ibsCacheTxCount summary
          , "load" .= txCacheLoad summary
          ]

  forHuman = \case
    TraceLeiosFetchClientBlockArrived peer point _ ->
      "Endorser block " <> pretty point <> " arrived from " <> showT peer
    TraceLeiosFetchClientBlockTxSources point sources summary ->
      "Endorser block "
        <> pretty point
        <> ": "
        <> showT (btsLocalFills sources)
        <> " txs from other points, "
        <> showT (btsMempool sources)
        <> " from the mempool, "
        <> showT (btsRemaining sources)
        <> " remaining"
        <> foldMap summaryHuman summary
    TraceLeiosFetchClientTxsArrived peer point _ ->
      "Transactions of endorser block " <> pretty point <> " arrived from " <> showT peer
    TraceLeiosFetchClientBlockAcquired point _ -> "Acquired endorser block " <> pretty point
    TraceLeiosFetchClientBlockTxsAcquired point _ ->
      "Acquired the transactions of endorser block " <> pretty point
    TraceLeiosFetchClientClosureSummary point summary ->
      "Closure acquisition " <> pretty point <> ": " <> showT summary
    TraceLeiosFetchClientPolicy peer invocation event ->
      "LeiosFetch invocation " <> showT invocation <> " for " <> showT peer <> ": " <> showT event
   where
    pretty = Text.pack . prettyLeiosPoint
    summaryHuman summary =
      "; the LeiosTxCache already held "
        <> showT (ibsAcquired summary)
        <> " of them, validated "
        <> showT (ibsValidated summary)
        <> ", and is at load "
        <> showT (txCacheLoad summary)

  asMetrics = \case
    TraceLeiosFetchClientBlockArrived _peer _point arrival -> arrivalMetrics "leiosFetchBody" arrival
    TraceLeiosFetchClientTxsArrived _peer _point arrival -> arrivalMetrics "leiosFetchTxs" arrival
    TraceLeiosFetchClientBlockTxSources{} -> []
    TraceLeiosFetchClientBlockAcquired{} -> []
    TraceLeiosFetchClientBlockTxsAcquired{} -> []
    TraceLeiosFetchClientClosureSummary{} -> []
    TraceLeiosFetchClientPolicy{} -> []
   where
    arrivalMetrics prefix (MkFetchArrivalBytes invalid evicted good extra) =
      [ CounterM (prefix <> "InvalidBytes") (Just (fromIntegral invalid))
      , CounterM (prefix <> "EvictedBytes") (Just (fromIntegral evicted))
      , CounterM (prefix <> "GoodBytes") (Just (fromIntegral good))
      , CounterM (prefix <> "ExtraBytes") (Just (fromIntegral extra))
      ]

-- | How full the LeiosTxCache was: the txs it held over those it is sized for.
txCacheLoad :: LeiosTxCacheInsertBodySummary -> Double
txCacheLoad summary =
  fromIntegral (ibsCacheTxCount summary) / fromIntegral (ibsCacheCapacity summary)

instance MetaTrace (TraceLeiosFetchClientEvent peer) where
  namespaceFor = \case
    TraceLeiosFetchClientBlockArrived{} -> Namespace [] ["BlockArrived"]
    TraceLeiosFetchClientBlockTxSources{} -> Namespace [] ["BlockTxSources"]
    TraceLeiosFetchClientTxsArrived{} -> Namespace [] ["TxsArrived"]
    TraceLeiosFetchClientBlockAcquired{} -> Namespace [] ["BlockAcquired"]
    TraceLeiosFetchClientBlockTxsAcquired{} -> Namespace [] ["BlockTxsAcquired"]
    TraceLeiosFetchClientClosureSummary{} -> Namespace [] ["ClosureSummary"]
    TraceLeiosFetchClientPolicy _ _ event -> Namespace [] [routineName event]

  severityFor (Namespace _ ["BlockArrived"]) _ = Just Debug
  severityFor (Namespace _ ["BlockTxSources"]) _ = Just Info
  severityFor (Namespace _ ["TxsArrived"]) _ = Just Debug
  severityFor (Namespace _ ["BlockAcquired"]) _ = Just Info
  severityFor (Namespace _ ["BlockTxsAcquired"]) _ = Just Info
  severityFor (Namespace _ [name]) _ | name `elem` routineNames || name == "ClosureSummary" = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["BlockArrived"]) =
    Just
      "An endorser block arrived. Its bytes are invalid if it failed its checks, evicted if its point was pruned before its write settled, extra if the node is already preparing or holding this body, and good otherwise. One the node writes is traced once its write settles."
  documentFor (Namespace _ ["BlockTxSources"]) =
    Just
      "How many of an endorser block's transactions the node copies from other points, takes from its mempool, and has yet to get, as it writes the body. If the LeiosTxCache took the body in then, also how many of them it already held, how many of those it had validated, and its load."
  documentFor (Namespace _ ["TxsArrived"]) =
    Just
      "Some of an endorser block's transactions arrived. The whole reply is invalid if it failed its checks. Otherwise each transaction's bytes are evicted if its point was pruned or the LeiosTxCache no longer retains the point, extra if its job was already done or the LeiosTxCache already held it, and good otherwise. A reply is traced once its write, if any, lands."
  documentFor (Namespace _ ["BlockAcquired"]) =
    Just
      "The body was acquired. Age runs from slot onset to intake of the fetched or forged body, before local storage work."
  documentFor (Namespace _ ["BlockTxsAcquired"]) =
    Just
      "The closure was acquired. Age runs from slot onset to intake of the reply or forged block that completed it."
  documentFor (Namespace _ ["ClosureSummary"]) =
    Just
      "Distinct closure payload bytes by origin, excluding framing, retries and redundant wire traffic."
  documentFor (Namespace _ [name])
    | name `elem` routineNames =
        Just "An ordinary fetch policy transition, captured by its original request or invocation owner."
  documentFor _ = Nothing

  metricsDocFor (Namespace _ ["BlockArrived"]) =
    [ ("leiosFetchBodyInvalidBytes", "Bytes of endorser blocks that failed their checks")
    ,
      ( "leiosFetchBodyEvictedBytes"
      , "Bytes of endorser blocks whose point was pruned before their write settled"
      )
    , ("leiosFetchBodyGoodBytes", "Bytes of endorser blocks the node needed")
    , ("leiosFetchBodyExtraBytes", "Bytes of endorser blocks the node was already preparing or holding")
    ]
  metricsDocFor (Namespace _ ["TxsArrived"]) =
    [ ("leiosFetchTxsInvalidBytes", "Bytes of transaction replies that failed their checks")
    , ("leiosFetchTxsEvictedBytes", "Bytes of transactions the node no longer tracked")
    , ("leiosFetchTxsGoodBytes", "Bytes of transactions the node needed")
    , ("leiosFetchTxsExtraBytes", "Bytes of transactions the node already had")
    ]
  metricsDocFor _ = []

  allNamespaces =
    [ Namespace [] ["BlockArrived"]
    , Namespace [] ["BlockTxSources"]
    , Namespace [] ["TxsArrived"]
    , Namespace [] ["BlockAcquired"]
    , Namespace [] ["BlockTxsAcquired"]
    ]
      ++ [Namespace [] [name] | name <- "ClosureSummary" : routineNames]

pointFields :: LeiosPoint -> Aeson.Object
pointFields (MkLeiosPoint (SlotNo slot) ebHash) =
  mconcat ["slot" .= slot, "ebHash" .= String (Text.pack (hashToStringAsHex ebHash))]

-- The exceptions these events carry disconnect only the client, not the whole
-- node, so their fields are rendered for structured logging, rather than left
-- to the network layer's traces of the same exceptions, which 'show' them.
instance LogFormatting TraceLeiosFetchServerEvent where
  forMachine _dtal = \case
    TraceLeiosFetchServerBlockRequested point ->
      mconcat ["kind" .= String "BlockRequested", pointFields point]
    TraceLeiosFetchServerBlockServed point bytes ->
      mconcat ["kind" .= String "BlockServed", pointFields point, "bytes" .= bytes]
    TraceLeiosFetchServerTxsRequested point txCount ->
      mconcat ["kind" .= String "TxsRequested", pointFields point, "txCount" .= txCount]
    TraceLeiosFetchServerTxsServed point txCount bytes ->
      mconcat
        ["kind" .= String "TxsServed", pointFields point, "txCount" .= txCount, "bytes" .= bytes]
    TraceLeiosFetchServerInvalidRequest exn -> case exn of
      ExnLeiosUnknownBlockRequested point ->
        mconcat ["kind" .= String "UnknownBlock", pointFields point]
      ExnLeiosUnknownTxsRequested point offsets ->
        mconcat ["kind" .= String "UnknownTxs", pointFields point, "offsets" .= offsets]
    TraceLeiosFetchServerBlockDbFailure point err ->
      mconcat ["kind" .= String "BlockDbFailure", pointFields point, "exception" .= err]
    TraceLeiosFetchServerTxsDbFailure point txsBitmap err ->
      mconcat
        [ "kind" .= String "TxsDbFailure"
        , pointFields point
        , "bitmaps" .= SparseBitmap.pretty txsBitmap
        , "exception" .= err
        ]
    TraceLeiosFetchServerOpenReaderDbFailure err ->
      mconcat ["kind" .= String "OpenReaderDbFailure", "exception" .= err]

  forHuman = \case
    TraceLeiosFetchServerBlockRequested point ->
      "Requested endorser block " <> pretty point
    TraceLeiosFetchServerBlockServed point bytes ->
      "Served endorser block " <> pretty point <> ", " <> showT bytes <> " bytes"
    TraceLeiosFetchServerTxsRequested point txCount ->
      "Requested " <> showT txCount <> " transactions of endorser block " <> pretty point
    TraceLeiosFetchServerTxsServed point txCount bytes ->
      "Served "
        <> showT txCount
        <> " transactions of endorser block "
        <> pretty point
        <> ", "
        <> showT bytes
        <> " bytes"
    TraceLeiosFetchServerInvalidRequest exn -> case exn of
      ExnLeiosUnknownBlockRequested point ->
        "Disconnecting a client that requested endorser block " <> pretty point <> ", which is not held"
      ExnLeiosUnknownTxsRequested point offsets ->
        "Disconnecting a client that requested transactions of endorser block "
          <> pretty point
          <> " at offsets "
          <> showT offsets
          <> ", which are not held"
    TraceLeiosFetchServerBlockDbFailure point err ->
      "Disconnecting a client, since reading its requested endorser block "
        <> pretty point
        <> " from the LeiosDB failed: "
        <> Text.pack (displayException err)
    TraceLeiosFetchServerTxsDbFailure point _txsBitmap err ->
      "Disconnecting a client, since reading its requested transactions of endorser block "
        <> pretty point
        <> " from the LeiosDB failed: "
        <> Text.pack (displayException err)
    TraceLeiosFetchServerOpenReaderDbFailure err ->
      "Disconnecting a client, since opening its LeiosDB reader failed: "
        <> Text.pack (displayException err)
   where
    pretty = Text.pack . prettyLeiosPoint

instance MetaTrace TraceLeiosFetchServerEvent where
  namespaceFor = \case
    TraceLeiosFetchServerBlockRequested{} -> Namespace [] ["BlockRequested"]
    TraceLeiosFetchServerBlockServed{} -> Namespace [] ["BlockServed"]
    TraceLeiosFetchServerTxsRequested{} -> Namespace [] ["TxsRequested"]
    TraceLeiosFetchServerTxsServed{} -> Namespace [] ["TxsServed"]
    TraceLeiosFetchServerInvalidRequest ExnLeiosUnknownBlockRequested{} -> Namespace [] ["UnknownBlock"]
    TraceLeiosFetchServerInvalidRequest ExnLeiosUnknownTxsRequested{} -> Namespace [] ["UnknownTxs"]
    TraceLeiosFetchServerBlockDbFailure{} -> Namespace [] ["BlockDbFailure"]
    TraceLeiosFetchServerTxsDbFailure{} -> Namespace [] ["TxsDbFailure"]
    TraceLeiosFetchServerOpenReaderDbFailure{} -> Namespace [] ["OpenReaderDbFailure"]

  severityFor (Namespace _ ["BlockRequested"]) _ = Just Debug
  severityFor (Namespace _ ["BlockServed"]) _ = Just Info
  severityFor (Namespace _ ["TxsRequested"]) _ = Just Debug
  severityFor (Namespace _ ["TxsServed"]) _ = Just Info
  severityFor (Namespace _ ["UnknownBlock"]) _ = Just Notice
  severityFor (Namespace _ ["UnknownTxs"]) _ = Just Notice
  severityFor (Namespace _ ["BlockDbFailure"]) _ = Just Error
  severityFor (Namespace _ ["TxsDbFailure"]) _ = Just Error
  severityFor (Namespace _ ["OpenReaderDbFailure"]) _ = Just Error
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["BlockRequested"]) =
    Just "A client requested an endorser block."
  documentFor (Namespace _ ["BlockServed"]) =
    Just "The server sent a client an endorser block."
  documentFor (Namespace _ ["TxsRequested"]) =
    Just "A client requested some of an endorser block's transactions."
  documentFor (Namespace _ ["TxsServed"]) =
    Just "The server sent a client some of an endorser block's transactions."
  documentFor (Namespace _ ["UnknownBlock"]) =
    Just
      "A client requested an endorser block that the node does not hold, so the server disconnects it."
  documentFor (Namespace _ ["UnknownTxs"]) =
    Just
      "A client requested transactions that the node does not hold, so the server disconnects it."
  documentFor (Namespace _ ["BlockDbFailure"]) =
    Just
      "Reading a client's requested endorser block from the LeiosDB failed, so the server disconnects the client."
  documentFor (Namespace _ ["TxsDbFailure"]) =
    Just
      "Reading a client's requested transactions from the LeiosDB failed, so the server disconnects the client."
  documentFor (Namespace _ ["OpenReaderDbFailure"]) =
    Just "Opening the server's LeiosDB reader failed, so the server disconnects the client."
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["BlockRequested"]
    , Namespace [] ["BlockServed"]
    , Namespace [] ["TxsRequested"]
    , Namespace [] ["TxsServed"]
    , Namespace [] ["UnknownBlock"]
    , Namespace [] ["UnknownTxs"]
    , Namespace [] ["BlockDbFailure"]
    , Namespace [] ["TxsDbFailure"]
    , Namespace [] ["OpenReaderDbFailure"]
    ]

instance LogFormatting (AnyMessage (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)) where
  forMachine _dtal (AnyMessageAndAgency _stok msg) = case msg of
    MsgLeiosBlockRequest (MkLeiosPoint slot ebHash) ->
      mconcat ["kind" .= String "MsgLeiosBlockRequest", ebPoint slot ebHash]
    MsgLeiosBlock eb@(Serialised bytes) ->
      mconcat
        [ "kind" .= String "MsgLeiosBlock"
        , "ebHash" .= ebHashValue (hashSerialisedEndorserBlock eb)
        , "ebBytesSize" .= BSL.length bytes
        ]
    MsgLeiosBlockTxsRequest (MkLeiosPoint slot ebHash) bitmaps ->
      mconcat
        [ "kind" .= String "MsgLeiosBlockTxsRequest"
        , ebPoint slot ebHash
        , "numTxs" .= SparseBitmap.popCount bitmaps
        , "bitmaps" .= SparseBitmap.pretty bitmaps
        ]
    MsgLeiosBlockTxs txs ->
      mconcat
        [ "kind" .= String "MsgLeiosBlockTxs"
        , "numTxs" .= length txs
        , "txsBytesSize" .= sum (fmap (BS.length . leiosTxBytes) txs)
        ]
    MsgDone -> "kind" .= String "MsgDone"
   where
    ebHashValue :: EndorserBlockHash -> Value
    ebHashValue = String . Text.pack . hashToStringAsHex

    ebPoint :: SlotNo -> EndorserBlockHash -> Object
    ebPoint (SlotNo slot) ebHash = mconcat ["ebSlot" .= slot, "ebHash" .= ebHashValue ebHash]

instance MetaTrace (AnyMessage (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)) where
  namespaceFor (AnyMessageAndAgency _stok msg) = case msg of
    MsgLeiosBlockRequest{} -> Namespace [] ["BlockRequest"]
    MsgLeiosBlock{} -> Namespace [] ["Block"]
    MsgLeiosBlockTxsRequest{} -> Namespace [] ["BlockTxsRequest"]
    MsgLeiosBlockTxs{} -> Namespace [] ["BlockTxs"]
    MsgDone -> Namespace [] ["Done"]

  severityFor _ _ = Just Debug

  documentFor (Namespace _ ["BlockRequest"]) =
    Just "The client requests the endorser block at a point."
  documentFor (Namespace _ ["Block"]) =
    Just "The server sends the endorser block requested."
  documentFor (Namespace _ ["BlockTxsRequest"]) =
    Just "The client requests the transactions of an endorser block that the bitmaps name."
  documentFor (Namespace _ ["BlockTxs"]) =
    Just "The server sends the transactions requested."
  documentFor (Namespace _ ["Done"]) =
    Just "The client ends the protocol."
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["BlockRequest"]
    , Namespace [] ["Block"]
    , Namespace [] ["BlockTxsRequest"]
    , Namespace [] ["BlockTxs"]
    , Namespace [] ["Done"]
    ]

-- These format only detached scalar facts; the source events contain no
-- response vectors, request commitments, candidate maps or live state readers.
instance (LogFormatting peer, Show peer) => LogFormatting (TraceLeiosFetchDetailEvent peer) where
  forMachine dtal (TraceLeiosFetchDetailEvent peer invocation event) =
    mconcat ["peer" .= forMachine dtal peer, "invocation" .= invocation, detailFields event]
  forHuman (TraceLeiosFetchDetailEvent peer invocation event) =
    "LeiosFetch invocation " <> showT invocation <> " for " <> showT peer <> ": " <> showT event

instance MetaTrace (TraceLeiosFetchDetailEvent peer) where
  namespaceFor (TraceLeiosFetchDetailEvent _ _ event) = Namespace [] [detailName event]
  severityFor (Namespace _ [name]) _ | name `elem` detailNames = Just Debug
  severityFor _ _ = Nothing
  documentFor (Namespace _ [name])
    | name `elem` detailNames =
        Just
          "A request event with its original monotonic timestamps. The detail tracer can be disabled independently."
  documentFor _ = Nothing
  allNamespaces = [Namespace [] [name] | name <- detailNames]

routineName :: FetchRoutine -> Text.Text
routineName = \case
  FetchUpstreamChanged{} -> "UpstreamStateChanged"
  FetchHedgeOpened{} -> "HedgeOpened"
  FetchBodyWon{} -> "BodyWinner"
  FetchPenaltyCharged{} -> "PenaltyCharged"
  FetchInvocationClosed{} -> "InvocationClosed"
  FetchRegistrationRemoved{} -> "RegistrationRemoved"

routineNames :: [Text.Text]
routineNames =
  [ "UpstreamStateChanged"
  , "HedgeOpened"
  , "BodyWinner"
  , "PenaltyCharged"
  , "InvocationClosed"
  , "RegistrationRemoved"
  ]

routineFields :: FetchRoutine -> Aeson.Object
routineFields event = mconcat ["kind" .= routineName event, fields]
 where
  fields = case event of
    FetchUpstreamChanged blocked -> "blocked" .= blocked
    FetchHedgeOpened request cause -> mconcat [requestFields request, "cause" .= showT cause]
    FetchBodyWon request actual -> mconcat [requestFields request, "actualBytes" .= actual, "stage" .= String "WriterAccepted"]
    FetchPenaltyCharged request at previous effective following ->
      mconcat
        [ requestFields request
        , "eventAt" .= seconds at
        , "savedBefore" .= penaltyFields previous
        , "effectiveBefore" .= P.scoreValue effective
        , "savedAfter" .= penaltyFields following
        ]
    FetchInvocationClosed used failed -> mconcat [usageFields used, "failed" .= failed]
    FetchRegistrationRemoved used -> usageFields used

requestFields :: FetchRequest -> Aeson.Object
requestFields (FetchRequest ordinal point job bytes) =
  mconcat
    [pointFields point, "ordinal" .= ordinal, "job" .= strictMaybeToMaybe job, "payloadBytes" .= bytes]

usageFields :: FetchUsage -> Aeson.Object
usageFields (FetchUsage bytes bodies byteLimit bodyLimit) =
  mconcat
    [ "txBytesReserved" .= bytes
    , "bodiesReserved" .= bodies
    , "txByteLimit" .= byteLimit
    , "bodyCountLimit" .= bodyLimit
    ]

penaltyFields :: P.Snapshot -> Aeson.Object
penaltyFields value =
  mconcat
    [ "score" .= P.scoreValue (P.savedScore value)
    , "at" .= fmap seconds (strictMaybeToMaybe (P.savedAt value))
    ]

summaryFields :: ClosureSummary -> Aeson.Object
summaryFields (ClosureSummary total local network transactions missing forged) =
  mconcat
    [ "closureBytes" .= total
    , "localBytes" .= local
    , "uniqueNetworkBytes" .= network
    , "uniqueNetworkTransactions" .= transactions
    , "missingAtBodyBytes" .= missing
    , "completedByForge" .= forged
    ]

detailName :: FetchDetail -> Text.Text
detailName = \case
  FetchAdmitted{} -> "RequestAdmitted"
  FetchTransition{} -> "Transition"
  FetchHeadActivated{} -> "HeadActivated"
  FetchPressureChanged{} -> "PeerPressureChanged"

detailNames :: [Text.Text]
detailNames = ["RequestAdmitted", "Transition", "HeadActivated", "PeerPressureChanged"]

detailFields :: FetchDetail -> Aeson.Object
detailFields event = mconcat ["kind" .= detailName event, fields]
 where
  fields = case event of
    FetchAdmitted request (FetchBudget rate rtt transfer cold source) at used selected ->
      mconcat
        [ requestFields request
        , usageFields used
        , "eventAt" .= seconds at
        , "minimumBitsPerSecond" .= rate
        , "rttAllowanceSeconds" .= duration rtt
        , "transferSeconds" .= duration transfer
        , "startupSeconds" .= duration cold
        , "rttSource" .= showT source
        , maybe mempty selectionFields (strictMaybeToMaybe selected)
        ]
    FetchTransition request phase at used ->
      mconcat
        [requestFields request, usageFields used, "phase" .= showT phase, "eventAt" .= seconds at]
    FetchHeadActivated request started deadline continuous ->
      mconcat
        [ requestFields request
        , "headStart" .= seconds started
        , "deadline" .= seconds deadline
        , "continuous" .= continuous
        ]
    FetchPressureChanged limits used -> mconcat [usageFields used, "limits" .= map showT limits]

selectionFields :: FetchSelection -> Aeson.Object
selectionFields (FetchSelection at score offered) =
  mconcat
    [ "selectionAt" .= seconds at
    , "selectionScore" .= P.scoreValue score
    , "firstClosureOfferAt" .= fmap seconds (strictMaybeToMaybe offered)
    ]

seconds :: Time -> Double
seconds (Time value) = duration value

duration :: DiffTime -> Double
duration = realToFrac
