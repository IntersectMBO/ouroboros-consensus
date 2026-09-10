{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Ouroboros.Consensus.Tracing.Consensus
  ( initialClientMetrics
  , calculateBlockFetchClientMetrics
  , servedBlockLatest
  , ClientMetrics
  , txsMempoolTimeoutSoftCounterName
  , txsSyncDurationTotalCounterName
  , impliesMempoolTimeoutSoft
  ) where

import qualified Cardano.Crypto.Hash.Class as Crypto
import qualified Cardano.KESAgent.Processes.ServiceClient as Agent
import Cardano.Logging
import Cardano.Protocol.TPraos.OCert (KESPeriod (..))
import Cardano.Slotting.Slot (WithOrigin (..))
import Control.Exception (displayException)
import Control.Monad (guard)
import Data.Aeson (ToJSON, Value (..), object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import Data.Foldable (Foldable (toList))
import Data.Int (Int64)
import Data.IntPSQ (IntPSQ)
import qualified Data.IntPSQ as Pq
import qualified Data.Text as Text
import Data.Time (NominalDiffTime)
import Data.Word (Word32, Word64)
import Network.TypedProtocol.Core
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime (SystemStart (..))
import Ouroboros.Consensus.BlockchainTime.WallClock.Util (TraceBlockchainTimeEvent (..))
import Ouroboros.Consensus.Cardano.Block
import Ouroboros.Consensus.Genesis.Governor
  ( DensityBounds (..)
  , GDDDebugInfo (..)
  , TraceGDDEvent (..)
  )
import Ouroboros.Consensus.Ledger.Extended (ExtValidationError)
import Ouroboros.Consensus.Ledger.Inspect (LedgerEvent (..), LedgerUpdate, LedgerWarning)
import Ouroboros.Consensus.Ledger.SupportsMempool
  ( ApplyTxErr
  , ByteSize32 (..)
  , HasTxId
  , LedgerSupportsMempool
  , TxEbMeasureByteSize (..)
  , TxLimits (mempoolEbReservation)
  , TxMeasurePhase1Metrics (..)
  , TxMeasurePhase2Metrics (..)
  , txForgetValidated
  , txId
  )
import Ouroboros.Consensus.Ledger.SupportsProtocol
import Ouroboros.Consensus.Leios.Types
  ( EndorserBlock
  , LeiosPoint (..)
  , encodeEndorserBlockSize
  , endorserBlockHash
  , endorserBlockReferences
  , prettyLeiosPoint
  )
import Ouroboros.Consensus.Mempool
  ( MempoolRejectionDetails (..)
  , MempoolSize (..)
  , TraceEventMempool (..)
  , TransactionsToForge (..)
  , jsonMempoolRejectionDetails
  )
import Ouroboros.Consensus.MiniProtocol.BlockFetch.Server
  ( TraceBlockFetchServerEvent (..)
  )
import qualified Ouroboros.Consensus.MiniProtocol.ChainSync.Client as ChainSync
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client.Jumping as Jumping
import Ouroboros.Consensus.MiniProtocol.ChainSync.Client.State (JumpInfo (..))
import Ouroboros.Consensus.MiniProtocol.ChainSync.Server
import Ouroboros.Consensus.MiniProtocol.LocalTxSubmission.Server
  ( TraceLocalTxSubmissionServerEvent (..)
  )
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.Inbound
  ( NumObjectsProcessed (..)
  , TraceObjectDiffusionInbound (..)
  )
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.Outbound
  ( TraceObjectDiffusionOutbound (..)
  )
import Ouroboros.Consensus.Node.GSM
import Ouroboros.Consensus.Node.Run (SerialiseNodeToNodeConstraints, estimateBlockSize)
import Ouroboros.Consensus.Node.Tracers
import qualified Ouroboros.Consensus.Peras.Cert.Inclusion as Peras
import qualified Ouroboros.Consensus.Peras.Voting.Rules as Peras
import qualified Ouroboros.Consensus.Protocol.Ledger.HotKey as HotKey
import Ouroboros.Consensus.Protocol.Praos.AgentClient
import Ouroboros.Consensus.Tracing.ConsensusStartupException ()
import Ouroboros.Consensus.Tracing.ConvertTxId (ConvertTxId (..))
import Ouroboros.Consensus.Tracing.Formatting ()
import Ouroboros.Consensus.Tracing.KESInfo (HasKESInfo (..))
import Ouroboros.Consensus.Tracing.Render
import Ouroboros.Consensus.Util.Enclose
import Ouroboros.Consensus.Util.TimeBoundedLoop (DoneType (EndReached, TimeoutReached))
import qualified Ouroboros.Network.AnchoredFragment as AF
import qualified Ouroboros.Network.AnchoredSeq as AS
import Ouroboros.Network.Block hiding (blockPrevHash)
import Ouroboros.Network.BlockFetch.ClientState (TraceLabelPeer (..))
import qualified Ouroboros.Network.BlockFetch.ClientState as BlockFetch
import Ouroboros.Network.BlockFetch.Decision
import Ouroboros.Network.BlockFetch.Decision.Trace (TraceDecisionEvent (..))
import Ouroboros.Network.OrphanInstances ()
import Ouroboros.Network.SizeInBytes (SizeInBytes (..))

enclosingValue :: ToJSON a => Enclosing' a -> Value
enclosingValue RisingEdge = object ["edge" .= String "Starting"]
enclosingValue (FallingEdgeWith a) = object ["edge" .= toJSON a]

--------------------------------------------------------------------------------
--   TraceLabelCreds peer a
--------------------------------------------------------------------------------

instance LogFormatting a => LogFormatting (TraceLabelCreds a) where
  forMachine dtal (TraceLabelCreds creds a) =
    mconcat $ ("credentials" .= toJSON creds) : [forMachine dtal a]

  forHuman (TraceLabelCreds creds a) =
    "With label " <> (Text.pack . show) creds <> ", " <> forHuman a
  asMetrics (TraceLabelCreds _creds a) =
    asMetrics a

instance MetaTrace a => MetaTrace (TraceLabelCreds a) where
  namespaceFor (TraceLabelCreds _label obj) = (nsCast . namespaceFor) obj
  severityFor ns Nothing = severityFor (nsCast ns :: Namespace a) Nothing
  severityFor ns (Just (TraceLabelCreds _label obj)) =
    severityFor (nsCast ns :: Namespace a) (Just obj)
  privacyFor ns Nothing = privacyFor (nsCast ns :: Namespace a) Nothing
  privacyFor ns (Just (TraceLabelCreds _label obj)) =
    privacyFor (nsCast ns :: Namespace a) (Just obj)
  detailsFor ns Nothing = detailsFor (nsCast ns :: Namespace a) Nothing
  detailsFor ns (Just (TraceLabelCreds _label obj)) =
    detailsFor (nsCast ns :: Namespace a) (Just obj)
  documentFor ns = documentFor (nsCast ns :: Namespace a)
  metricsDocFor ns = metricsDocFor (nsCast ns :: Namespace a)
  allNamespaces = map nsCast (allNamespaces :: [Namespace a])

--------------------------------------------------------------------------------
--   TraceLabelPeer peer a
--------------------------------------------------------------------------------

instance
  (LogFormatting peer, Show peer, LogFormatting a) =>
  LogFormatting (TraceLabelPeer peer a)
  where
  forMachine dtal (TraceLabelPeer peerid a) =
    mconcat ["peer" .= forMachine dtal peerid] <> forMachine dtal a
  forHuman (TraceLabelPeer peerid a) =
    "Peer is: ("
      <> showT peerid
      <> "). "
      <> forHuman a
  asMetrics (TraceLabelPeer _peerid a) = asMetrics a

instance MetaTrace a => MetaTrace (TraceLabelPeer label a) where
  namespaceFor (TraceLabelPeer _label obj) = (nsCast . namespaceFor) obj
  severityFor ns Nothing = severityFor (nsCast ns :: Namespace a) Nothing
  severityFor ns (Just (TraceLabelPeer _label obj)) =
    severityFor (nsCast ns) (Just obj)
  privacyFor ns Nothing = privacyFor (nsCast ns :: Namespace a) Nothing
  privacyFor ns (Just (TraceLabelPeer _label obj)) =
    privacyFor (nsCast ns) (Just obj)
  detailsFor ns Nothing = detailsFor (nsCast ns :: Namespace a) Nothing
  detailsFor ns (Just (TraceLabelPeer _label obj)) =
    detailsFor (nsCast ns) (Just obj)
  documentFor ns = documentFor (nsCast ns :: Namespace a)
  metricsDocFor ns = metricsDocFor (nsCast ns :: Namespace a)
  allNamespaces = map nsCast (allNamespaces :: [Namespace a])

instance
  (LogFormatting (LedgerUpdate blk), LogFormatting (LedgerWarning blk)) =>
  LogFormatting (LedgerEvent blk)
  where
  forMachine dtal = \case
    LedgerUpdate update -> forMachine dtal update
    LedgerWarning warning -> forMachine dtal warning

--------------------------------------------------------------------------------
-- ChainSyncClient Tracer
--------------------------------------------------------------------------------

instance
  (ConvertRawHash blk, ConvertRawHash (Header blk), LedgerSupportsProtocol blk) =>
  LogFormatting (ChainSync.TraceChainSyncClientEvent blk)
  where
  forHuman = \case
    ChainSync.TraceDownloadedHeader pt _ ->
      mconcat
        [ "While following a candidate chain, we rolled forward by downloading a"
        , " header. "
        , showT (headerPoint pt)
        ]
    ChainSync.TraceRolledBack tip ->
      "While following a candidate chain, we rolled back to the given point: " <> showT tip
    ChainSync.TraceException exc ->
      "An exception was thrown by the Chain Sync Client. " <> showT exc
    ChainSync.TraceFoundIntersection{} ->
      mconcat
        [ "We found an intersection between our chain fragment and the"
        , " candidate's chain."
        ]
    ChainSync.TraceTermination res ->
      "The client has terminated. " <> showT res
    ChainSync.TraceValidatedHeader header ->
      "The header has been validated" <> showT (headerHash header)
    ChainSync.TraceWaitingBeyondForecastHorizon slotNo ->
      mconcat
        [ "The slot number " <> showT slotNo <> " is beyond the forecast horizon, the ChainSync client"
        , " cannot yet validate a header in this slot and therefore is waiting"
        ]
    ChainSync.TraceAccessingForecastHorizon slotNo ->
      mconcat
        [ "The slot number " <> showT slotNo <> ", which was previously beyond the forecast horizon, has now"
        , " entered it, and we can resume processing."
        ]
    ChainSync.TraceGaveLoPToken{} ->
      mconcat
        [ "Whether we added a token to the LoP bucket of the peer. Also carries"
        , "the considered header and the best block number known prior to this"
        , "header"
        ]
    ChainSync.TraceOfferJump point ->
      mconcat
        [ "ChainSync Jumping -- we are offering a jump to the server, to point: "
        , showT point
        ]
    ChainSync.TraceJumpResult (AcceptedJump instruction) ->
      mconcat
        [ "ChainSync Jumping -- the client accepted the jump to "
        , showT (jumpInstructionToPoint instruction)
        ]
    ChainSync.TraceJumpResult (RejectedJump instruction) ->
      mconcat
        [ "ChainSync Jumping -- the client rejected the jump to "
        , showT (jumpInstructionToPoint instruction)
        ]
    ChainSync.TraceJumpingWaitingForNextInstruction ->
      "ChainSync Jumping -- the client is blocked, waiting for its next instruction."
    ChainSync.TraceJumpingInstructionIs RunNormally ->
      "ChainSyncJumping -- the client is asked to run normally"
    ChainSync.TraceJumpingInstructionIs Restart ->
      mconcat
        [ "ChainSyncJumping -- the client is asked to restart. This is necessary"
        , "when disengaging a peer of which we know no point that we could set"
        , "the intersection of the ChainSync server to."
        ]
    ChainSync.TraceJumpingInstructionIs (JumpInstruction instruction) ->
      mconcat
        [ "ChainSync Jumping -- the client is asked to jump to "
        , showT (jumpInstructionToPoint instruction)
        ]
    ChainSync.TraceDrainingThePipe n ->
      "ChainSync client is draining the pipe. Pipelined messages expected: " <> showT (natToInt n)
   where
    jumpInstructionToPoint =
      AF.headPoint . jTheirFragment . \case
        JumpTo ji -> ji
        JumpToGoodPoint ji -> ji

  forMachine dtal = \case
    ChainSync.TraceDownloadedHeader h leios ->
      mconcat
        [ "kind" .= String "DownloadedHeader"
        , tipToObject (tipFromHeader h)
        , forMachine dtal leios
        ]
    ChainSync.TraceRolledBack tip ->
      mconcat
        [ "kind" .= String "RolledBack"
        , "tip" .= forMachine dtal tip
        ]
    ChainSync.TraceException exc ->
      mconcat
        [ "kind" .= String "Exception"
        , "exception" .= String (Text.pack $ show exc)
        ]
    ChainSync.TraceFoundIntersection{} ->
      mconcat
        [ "kind" .= String "FoundIntersection"
        ]
    ChainSync.TraceTermination reason ->
      mconcat
        [ "kind" .= String "Termination"
        , "reason" .= String (Text.pack $ show reason)
        ]
    ChainSync.TraceValidatedHeader header ->
      mconcat
        [ "kind" .= String "ValidatedHeader"
        , "headerHash" .= showT (headerHash header)
        ]
    ChainSync.TraceWaitingBeyondForecastHorizon slotNo ->
      mconcat
        [ "kind" .= String "WaitingBeyondForecastHorizon"
        , "slotNo" .= slotNo
        ]
    ChainSync.TraceAccessingForecastHorizon slotNo ->
      mconcat
        [ "kind" .= String "AccessingForecastHorizon"
        , "slotNo" .= slotNo
        ]
    ChainSync.TraceGaveLoPToken tokenAdded header aBlockNo ->
      mconcat
        [ "kind" .= String "TraceGaveLoPToken"
        , "tokenAdded" .= tokenAdded
        , "headerHash" .= showT (headerHash header)
        , "blockNo" .= aBlockNo
        ]
    ChainSync.TraceOfferJump point ->
      mconcat
        [ "kind" .= String "TraceOfferJump"
        , "point" .= showT point
        ]
    ChainSync.TraceJumpResult jumpResult ->
      mconcat
        [ "kind" .= String "TraceJumpResult"
        , "result" .= case jumpResult of
            AcceptedJump _ -> String "AcceptedJump"
            RejectedJump _ -> String "RejectedJump"
        ]
    ChainSync.TraceJumpingWaitingForNextInstruction ->
      mconcat
        [ "kind" .= String "TraceJumpingWaitingForNextInstruction"
        ]
    ChainSync.TraceJumpingInstructionIs instruction ->
      mconcat
        [ "kind" .= String "TraceJumpingInstructionIs"
        , "instr" .= instructionToObject instruction
        ]
    ChainSync.TraceDrainingThePipe n ->
      mconcat
        [ "kind" .= String "TraceDrainingThePipe"
        , "n" .= natToInt n
        ]
   where
    instructionToObject :: Instruction blk -> Aeson.Object
    instructionToObject = \case
      RunNormally ->
        mconcat ["kind" .= String "RunNormally"]
      Restart ->
        mconcat ["kind" .= String "Restart"]
      JumpInstruction info ->
        mconcat
          [ "kind" .= String "JumpInstruction"
          , "payload" .= jumpInstructionToObject info
          ]

    jumpInstructionToObject :: JumpInstruction blk -> Aeson.Object
    jumpInstructionToObject = \case
      JumpTo info ->
        mconcat
          [ "kind" .= String "JumpTo"
          , "point" .= showT (jumpInfoToPoint info)
          ]
      JumpToGoodPoint info ->
        mconcat
          [ "kind" .= String "JumpToGoodPoint"
          , "point" .= showT (jumpInfoToPoint info)
          ]

    jumpInfoToPoint = AF.headPoint . jTheirFragment

tipToObject :: forall blk. ConvertRawHash blk => Tip blk -> Aeson.Object
tipToObject = \case
  TipGenesis ->
    mconcat
      [ "slot" .= toJSON (0 :: Int)
      , "block" .= String "genesis"
      , "blockNo" .= toJSON ((-1) :: Int)
      ]
  Tip slot hash blockno ->
    mconcat
      [ "slot" .= slot
      , "block" .= String (renderHeaderHash (Proxy @blk) hash)
      , "blockNo" .= blockno
      ]

instance MetaTrace (ChainSync.TraceChainSyncClientEvent blk) where
  namespaceFor = \case
    ChainSync.TraceDownloadedHeader{} ->
      Namespace [] ["DownloadedHeader"]
    ChainSync.TraceRolledBack{} ->
      Namespace [] ["RolledBack"]
    ChainSync.TraceException{} ->
      Namespace [] ["Exception"]
    ChainSync.TraceFoundIntersection{} ->
      Namespace [] ["FoundIntersection"]
    ChainSync.TraceTermination{} ->
      Namespace [] ["Termination"]
    ChainSync.TraceValidatedHeader{} ->
      Namespace [] ["ValidatedHeader"]
    ChainSync.TraceWaitingBeyondForecastHorizon{} ->
      Namespace [] ["WaitingBeyondForecastHorizon"]
    ChainSync.TraceAccessingForecastHorizon{} ->
      Namespace [] ["AccessingForecastHorizon"]
    ChainSync.TraceGaveLoPToken{} ->
      Namespace [] ["GaveLoPToken"]
    ChainSync.TraceOfferJump _ ->
      Namespace [] ["OfferJump"]
    ChainSync.TraceJumpResult _ ->
      Namespace [] ["JumpResult"]
    ChainSync.TraceJumpingWaitingForNextInstruction ->
      Namespace [] ["JumpingWaitingForNextInstruction"]
    ChainSync.TraceJumpingInstructionIs _ ->
      Namespace [] ["JumpingInstructionIs"]
    ChainSync.TraceDrainingThePipe _ ->
      Namespace [] ["DrainingThePipe"]

  severityFor ns _ =
    case ns of
      Namespace _ ["DownloadedHeader"] ->
        Just Info
      Namespace _ ["RolledBack"] ->
        Just Notice
      Namespace _ ["Exception"] ->
        Just Warning
      Namespace _ ["FoundIntersection"] ->
        Just Info
      Namespace _ ["Termination"] ->
        Just Notice
      Namespace _ ["ValidatedHeader"] ->
        Just Debug
      Namespace _ ["WaitingBeyondForecastHorizon"] ->
        Just Debug
      Namespace _ ["AccessingForecastHorizon"] ->
        Just Debug
      Namespace _ ["GaveLoPToken"] ->
        Just Debug
      Namespace _ ["OfferJump"] ->
        Just Debug
      Namespace _ ["JumpResult"] ->
        Just Debug
      Namespace _ ["JumpingWaitingForNextInstruction"] ->
        Just Debug
      Namespace _ ["JumpingInstructionIs"] ->
        Just Debug
      Namespace _ ["DrainingThePipe"] ->
        Just Debug
      _ ->
        Nothing

  documentFor ns =
    case ns of
      Namespace _ ["DownloadedHeader"] ->
        Just $
          mconcat
            [ "While following a candidate chain, we rolled forward by downloading a"
            , " header."
            ]
      Namespace _ ["RolledBack"] ->
        Just "While following a candidate chain, we rolled back to the given point."
      Namespace _ ["Exception"] ->
        Just "An exception was thrown by the Chain Sync Client."
      Namespace _ ["FoundIntersection"] ->
        Just $
          mconcat
            [ "We found an intersection between our chain fragment and the"
            , " candidate's chain."
            ]
      Namespace _ ["Termination"] ->
        Just "The client has terminated."
      Namespace _ ["ValidatedHeader"] ->
        Just "The header has been validated"
      Namespace _ ["WaitingBeyondForecastHorizon"] ->
        Just "The slot number is beyond the forecast horizon"
      Namespace _ ["AccessingForecastHorizon"] ->
        Just "The slot number, which was previously beyond the forecast horizon, has now entered it"
      Namespace _ ["GaveLoPToken"] ->
        Just "May have added atoken to the LoP bucket of the peer"
      Namespace _ ["OfferJump"] ->
        Just "Offering a jump to the remote peer"
      Namespace _ ["JumpResult"] ->
        Just "Response to a jump offer (accept or reject)"
      Namespace _ ["JumpingWaitingForNextInstruction"] ->
        Just "The client is waiting for the next instruction"
      Namespace _ ["JumpingInstructionIs"] ->
        Just "The client got its next instruction"
      Namespace _ ["DrainingThePipe"] ->
        Just "The client is draining the pipe of messages"
      _ ->
        Nothing

  allNamespaces =
    [ Namespace [] ["DownloadedHeader"]
    , Namespace [] ["RolledBack"]
    , Namespace [] ["Exception"]
    , Namespace [] ["FoundIntersection"]
    , Namespace [] ["Termination"]
    , Namespace [] ["ValidatedHeader"]
    , Namespace [] ["WaitingBeyondForecastHorizon"]
    , Namespace [] ["AccessingForecastHorizon"]
    , Namespace [] ["GaveLoPToken"]
    , Namespace [] ["OfferJump"]
    , Namespace [] ["JumpResult"]
    , Namespace [] ["JumpingWaitingForNextInstruction"]
    , Namespace [] ["JumpingInstructionIs"]
    , Namespace [] ["DrainingThePipe"]
    ]

--------------------------------------------------------------------------------
-- ChainSyncServer Tracer
--------------------------------------------------------------------------------

instance
  ConvertRawHash blk =>
  LogFormatting (TraceChainSyncServerEvent blk)
  where
  forMachine dtal (TraceChainSyncServerUpdate tip update blocking enclosing) =
    mconcat $
      [ "kind" .= String "ChainSyncServer.Update"
      , "tip" .= tipToObject tip
      , case update of
          AddBlock pt -> "addBlock" .= renderPointForDetails dtal pt
          RollBack pt -> "rollBackTo" .= renderPointForDetails dtal pt
      , "blockingRead" .= case blocking of Blocking -> True; NonBlocking -> False
      ]
        <> ["risingEdge" .= True | RisingEdge <- [enclosing]]

  asMetrics (TraceChainSyncServerUpdate _tip (AddBlock _pt) _blocking FallingEdge) =
    [CounterM "served.header" Nothing]
  asMetrics (TraceChainSyncServerUpdate _tip (AddBlock _pt) _blocking _) = []
  asMetrics _ = []

instance MetaTrace (TraceChainSyncServerEvent blk) where
  namespaceFor TraceChainSyncServerUpdate{} = Namespace [] ["Update"]

  severityFor
    (Namespace _ ["Update"])
    (Just (TraceChainSyncServerUpdate _tip _upd _blocking enclosing)) =
      case enclosing of
        RisingEdge -> Just Info
        FallingEdge -> Just Debug
  severityFor (Namespace _ ["Update"]) Nothing = Just Info
  severityFor _ _ = Nothing

  metricsDocFor (Namespace _ ["Update"]) =
    [
      ( "served.header"
      , "A counter triggered only on header event with falling edge"
      )
    ]
  metricsDocFor _ = []

  documentFor (Namespace _ ["Update"]) =
    Just
      "A server read has occurred, either for an add block or a rollback"
  documentFor _ = Nothing

  allNamespaces = [Namespace [] ["Update"]]

--------------------------------------------------------------------------------
-- BlockFetchClient Metrics
--------------------------------------------------------------------------------

data CdfCounter = CdfCounter
  { limit :: !Double
  , counter :: !Int64
  }

decCdf :: Double -> CdfCounter -> CdfCounter
decCdf v cdf@CdfCounter{..}
  | v < limit = cdf{counter = counter - 1}
  | otherwise = cdf

incCdf :: Double -> CdfCounter -> CdfCounter
incCdf v cdf@CdfCounter{..}
  | v < limit = cdf{counter = counter + 1}
  | otherwise = cdf

data ClientMetrics = ClientMetrics
  { cmSlotMap :: IntPSQ Word64 NominalDiffTime
  , cmCdf1sVar :: !CdfCounter
  , cmCdf3sVar :: !CdfCounter
  , cmCdf5sVar :: !CdfCounter
  , cmDelay :: Double
  , cmBlockSize :: Word32
  , cmTraceIt :: Bool
  , cmTraceVars :: Bool
  }

instance LogFormatting ClientMetrics where
  forMachine _dtal _ = mempty
  asMetrics ClientMetrics{cmTraceIt = False} = []
  asMetrics ClientMetrics{..} =
    [ DoubleM "blockfetchclient.blockdelay" cmDelay
    , IntM "blockfetchclient.blocksize" (fromIntegral cmBlockSize)
    ]
      ++ lateBlockMetric
      ++ if cmTraceVars
        then
          [ cdfMetric "blockfetchclient.blockdelay.cdfOne" cmCdf1sVar
          , cdfMetric "blockfetchclient.blockdelay.cdfThree" cmCdf3sVar
          , cdfMetric "blockfetchclient.blockdelay.cdfFive" cmCdf5sVar
          ]
        else []
   where
    size = Pq.size cmSlotMap
    cdfMetric name var = DoubleM name (fromIntegral (counter var) / fromIntegral size)
    lateBlockMetric = [CounterM "blockfetchclient.lateblocks" Nothing | cmDelay > 5]

instance MetaTrace ClientMetrics where
  namespaceFor _ = Namespace [] ["ClientMetrics"]
  severityFor _ _ = Just Debug
  documentFor (Namespace _ ["ClientMetrics"]) =
    Just
      "Block fetch client metrics, recomputed on every completed block fetch: the\
      \ size and delay of the last block, how many fetches ran late, and the\
      \ distribution of fetch delays."
  documentFor _ = Nothing

  metricsDocFor (Namespace _ ["ClientMetrics"]) =
    [ ("blockfetchclient.blockdelay", "delay (s) of the latest block fetch")
    , ("blockfetchclient.blocksize", "block size (bytes) of the latest block fetch")
    , ("blockfetchclient.lateblocks", "number of block fetches that took longer than 5s")
    , ("blockfetchclient.blockdelay.cdfOne", "probability for block fetch to complete within 1s")
    , ("blockfetchclient.blockdelay.cdfThree", "probability for block fetch to complete within 3s")
    , ("blockfetchclient.blockdelay.cdfFive", "probability for block fetch to complete within 5s")
    ]
  metricsDocFor _ = []

  allNamespaces =
    [ Namespace [] ["ClientMetrics"]
    ]

initialClientMetrics :: ClientMetrics
initialClientMetrics =
  ClientMetrics
    Pq.empty
    (CdfCounter 1 0)
    (CdfCounter 3 0)
    (CdfCounter 5 0)
    0
    0
    False
    False

calculateBlockFetchClientMetrics ::
  ClientMetrics ->
  LoggingContext ->
  BlockFetch.TraceLabelPeer peer (BlockFetch.TraceFetchClientState header) ->
  ClientMetrics
calculateBlockFetchClientMetrics
  cm@ClientMetrics{..}
  _lc
  (TraceLabelPeer _ (BlockFetch.CompletedBlockFetch p _ _ _ forgeDelay blockSize)) =
    case pointSlot p of
      Origin -> nothingToDo
      At (SlotNo slotNo) ->
        if Pq.null cmSlotMap && forgeDelay > 20 -- During startup wait until we are in sync
          then nothingToDo
          else processSlot slotNo
   where
    nothingToDo = cm{cmTraceIt = False}
    delay = realToFrac forgeDelay

    processSlot slotNo
      | fromIntegral slotNo `Pq.member` cmSlotMap = nothingToDo -- Duplicate, only track the first
      | otherwise =
          let slotMap' = Pq.insert (fromIntegral slotNo) slotNo forgeDelay cmSlotMap
           in if Pq.size slotMap' > 1080 -- TODO: k/2, should come from config file
                then trimSlotMap slotMap' slotNo
                else updateMetrics slotMap'

    trimSlotMap slotMap' slotNo = case Pq.minView slotMap' of
      Nothing -> nothingToDo -- Error: Just inserted element
      Just (_, minSlotNo, realToFrac -> minDelay, slotMap'')
        | minSlotNo == slotNo -> nothingToDo
        | otherwise ->
            cm
              { cmCdf1sVar = adjust minDelay cmCdf1sVar
              , cmCdf3sVar = adjust minDelay cmCdf3sVar
              , cmCdf5sVar = adjust minDelay cmCdf5sVar
              , cmDelay = delay
              , cmBlockSize = getSizeInBytes blockSize
              , cmTraceVars = True
              , cmTraceIt = True
              , cmSlotMap = slotMap''
              }

    updateMetrics slotMap' =
      cm
        { cmCdf1sVar = update cmCdf1sVar
        , cmCdf3sVar = update cmCdf3sVar
        , cmCdf5sVar = update cmCdf5sVar
        , cmDelay = delay
        , cmBlockSize = getSizeInBytes blockSize
        , cmTraceVars = Pq.size cmSlotMap >= 45 -- wait until we have at least 45 samples before providing cdf estimates
        , cmTraceIt = True
        , cmSlotMap = slotMap'
        }

    update = incCdf delay
    adjust d = update . decCdf d
calculateBlockFetchClientMetrics cm _lc _ = cm

--------------------------------------------------------------------------------
-- BlockFetchDecision Tracer
--------------------------------------------------------------------------------

instance MetaTrace (TraceDecisionEvent peer (Header blk)) where
  namespaceFor PeersFetch{} = Namespace [] ["PeersFetch"]
  namespaceFor PeerStarvedUs{} = Namespace [] ["PeerStarvedUs"]

  severityFor (Namespace _ ["PeersFetch"]) _ = Just Debug
  severityFor (Namespace _ ["PeerStarvedUs"]) _ = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace [] ["PeersFetch"]) =
    Just "list of block-fetch decisions"
  documentFor (Namespace [] ["PeerStarvedUs"]) =
    Just "current peer starved us, the node will switch to a different peer"
  documentFor _ = Nothing

  allNamespaces =
    [Namespace [] ["PeersFetch"], Namespace [] ["PeerStarvedUs"]]

instance
  (Show peer, ToJSON peer, LogFormatting peer, HasHeader blk) =>
  LogFormatting (TraceDecisionEvent peer (Header blk))
  where
  forHuman = Text.pack . show

  forMachine dtal (PeersFetch xs) =
    mconcat
      [ "kind" .= String "PeerFetch"
      , "decisions" .= map (forMachine dtal) xs
      ]
  forMachine _dtal (PeerStarvedUs peer) =
    mconcat
      [ "kind" .= String "PeerStarvedUs"
      , "peer" .= toJSON peer
      ]

instance LogFormatting (FetchDecision [Point header]) where
  forMachine _dtal (Left decline) =
    mconcat
      [ "kind" .= String "FetchDecision declined"
      , "declined" .= String (showT decline)
      ]
  forMachine _dtal (Right results) =
    mconcat
      [ "kind" .= String "FetchDecision results"
      , "length" .= String (showT $ length results)
      ]

--------------------------------------------------------------------------------
-- BlockFetchClientState Tracer
--------------------------------------------------------------------------------

instance
  (HasHeader header, ConvertRawHash header) =>
  LogFormatting (BlockFetch.TraceFetchClientState header)
  where
  forMachine _dtal BlockFetch.AddedFetchRequest{} =
    mconcat ["kind" .= String "AddedFetchRequest"]
  forMachine _dtal BlockFetch.AcknowledgedFetchRequest{} =
    mconcat ["kind" .= String "AcknowledgedFetchRequest"]
  forMachine dtal (BlockFetch.SendFetchRequest af gsv) =
    mconcat $
      [ "kind" .= String "SendFetchRequest"
      , "head"
          .= String
            ( renderChainHash
                (renderHeaderHash (Proxy @header))
                (AF.headHash af)
            )
      , "length" .= toJSON (fragmentLength' af)
      ]
        ++ ["deltaq" .= toJSON gsv | dtal >= DDetailed]
   where
    -- NOTE: this ignores the Byron era with its EBB complication:
    -- the length would be underestimated by 1, if the AF is anchored
    -- at the epoch boundary.
    fragmentLength' :: AF.AnchoredFragment header -> Int
    fragmentLength' f = fromIntegral . unBlockNo $
      case (f, f) of
        (AS.Empty{}, AS.Empty{}) -> 0
        (firstHdr AS.:< _, _ AS.:> lastHdr) ->
          blockNo lastHdr - blockNo firstHdr + 1
  forMachine _dtal (BlockFetch.CompletedBlockFetch pt _ _ _ delay blockSize) =
    mconcat
      [ "kind" .= String "CompletedBlockFetch"
      , "delay" .= (realToFrac delay :: Double)
      , "size" .= getSizeInBytes blockSize
      , "block"
          .= String
            ( case pt of
                GenesisPoint -> "Genesis"
                BlockPoint _ h -> renderHeaderHash (Proxy @header) h
            )
      ]
  forMachine _dtal BlockFetch.CompletedFetchBatch{} =
    mconcat ["kind" .= String "CompletedFetchBatch"]
  forMachine _dtal BlockFetch.StartedFetchBatch{} =
    mconcat ["kind" .= String "StartedFetchBatch"]
  forMachine _dtal BlockFetch.RejectedFetchBatch{} =
    mconcat ["kind" .= String "RejectedFetchBatch"]
  forMachine _dtal (BlockFetch.ClientTerminating outstanding) =
    mconcat
      [ "kind" .= String "ClientTerminating"
      , "outstanding" .= outstanding
      ]

instance MetaTrace (BlockFetch.TraceFetchClientState header) where
  namespaceFor BlockFetch.AddedFetchRequest{} =
    Namespace [] ["AddedFetchRequest"]
  namespaceFor BlockFetch.AcknowledgedFetchRequest{} =
    Namespace [] ["AcknowledgedFetchRequest"]
  namespaceFor BlockFetch.SendFetchRequest{} =
    Namespace [] ["SendFetchRequest"]
  namespaceFor BlockFetch.StartedFetchBatch{} =
    Namespace [] ["StartedFetchBatch"]
  namespaceFor BlockFetch.CompletedFetchBatch{} =
    Namespace [] ["CompletedFetchBatch"]
  namespaceFor BlockFetch.CompletedBlockFetch{} =
    Namespace [] ["CompletedBlockFetch"]
  namespaceFor BlockFetch.RejectedFetchBatch{} =
    Namespace [] ["RejectedFetchBatch"]
  namespaceFor BlockFetch.ClientTerminating{} =
    Namespace [] ["ClientTerminating"]

  severityFor (Namespace _ ["AddedFetchRequest"]) _ = Just Info
  severityFor (Namespace _ ["AcknowledgedFetchRequest"]) _ = Just Info
  severityFor (Namespace _ ["SendFetchRequest"]) _ = Just Info
  severityFor (Namespace _ ["StartedFetchBatch"]) _ = Just Info
  severityFor (Namespace _ ["CompletedFetchBatch"]) _ = Just Info
  severityFor (Namespace _ ["CompletedBlockFetch"]) _ = Just Info
  severityFor (Namespace _ ["RejectedFetchBatch"]) _ = Just Info
  severityFor (Namespace _ ["ClientTerminating"]) _ = Just Notice
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["AddedFetchRequest"]) =
    Just $
      mconcat
        [ "The block fetch decision thread has added a new fetch instruction"
        , " consisting of one or more individual request ranges."
        ]
  documentFor (Namespace _ ["AcknowledgedFetchRequest"]) =
    Just $
      mconcat
        [ "Mark the point when the fetch client picks up the request added"
        , " by the block fetch decision thread. Note that this event can happen"
        , " fewer times than the 'AddedFetchRequest' due to fetch request merging."
        ]
  documentFor (Namespace _ ["SendFetchRequest"]) =
    Just $
      mconcat
        [ "Mark the point when fetch request for a fragment is actually sent"
        , " over the wire."
        ]
  documentFor (Namespace _ ["StartedFetchBatch"]) =
    Just $
      mconcat
        [ "Mark the start of receiving a streaming batch of blocks. This will"
        , " be followed by one or more 'CompletedBlockFetch' and a final"
        , " 'CompletedFetchBatch'"
        ]
  documentFor (Namespace _ ["CompletedFetchBatch"]) =
    Just
      "Mark the successful end of receiving a streaming batch of blocks."
  documentFor (Namespace _ ["CompletedBlockFetch"]) =
    Just
      ""
  documentFor (Namespace _ ["RejectedFetchBatch"]) =
    Just $
      mconcat
        [ "If the other peer rejects our request then we have this event"
        , " instead of 'StartedFetchBatch' and 'CompletedFetchBatch'."
        ]
  documentFor (Namespace _ ["ClientTerminating"]) =
    Just $
      mconcat
        [ "The client is terminating.  Log the number of outstanding"
        , " requests."
        ]
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["AddedFetchRequest"]
    , Namespace [] ["AcknowledgedFetchRequest"]
    , Namespace [] ["SendFetchRequest"]
    , Namespace [] ["StartedFetchBatch"]
    , Namespace [] ["CompletedFetchBatch"]
    , Namespace [] ["CompletedBlockFetch"]
    , Namespace [] ["RejectedFetchBatch"]
    , Namespace [] ["ClientTerminating"]
    ]

--------------------------------------------------------------------------------
-- BlockFetchServerEvent
--------------------------------------------------------------------------------

instance ConvertRawHash blk => LogFormatting (TraceBlockFetchServerEvent blk) where
  forMachine _dtal (TraceBlockFetchServerSendBlock blk) =
    mconcat
      [ "kind" .= String "BlockFetchServer"
      , "block"
          .= String
            ( renderChainHash
                @blk
                (renderHeaderHash (Proxy @blk))
                $ pointHash blk
            )
      ]
  asMetrics (TraceBlockFetchServerSendBlock _p) =
    [CounterM "served.block" Nothing]

instance MetaTrace (TraceBlockFetchServerEvent blk) where
  namespaceFor TraceBlockFetchServerSendBlock{} =
    Namespace [] ["SendBlock"]

  severityFor (Namespace [] ["SendBlock"]) _ =
    Just
      Info
  severityFor _ _ = Nothing

  metricsDocFor (Namespace [] ["SendBlock"]) =
    [ ("served.block", "This counter metric indicates how many blocks this node has served.")
    ,
      ( "served.block.latest"
      , "This counter metric indicates how many chain tip blocks this node has served."
      )
    ]
  metricsDocFor _ = []

  documentFor (Namespace [] ["SendBlock"]) =
    Just
      "The server sent a block to the peer."
  documentFor _ = Nothing

  allNamespaces = [Namespace [] ["SendBlock"]]

--------------------------------------------------------------------------------
-- Metric for server block latest
-- Only traces to EKG, no complete tracer!
--------------------------------------------------------------------------------

data ServedBlock = ServedBlock
  { maxSlotNo :: SlotNo
  , localUp :: Word64
  , servedBlocksLatest :: Word64
  }

instance LogFormatting ServedBlock where
  forMachine _mDtal ServedBlock{} = mempty

  asMetrics ServedBlock{..} =
    [IntM "served.block.latest" (fromIntegral servedBlocksLatest)]

emptyServedBlocks :: ServedBlock
emptyServedBlocks = ServedBlock 0 0 0

servedBlockLatest ::
  Maybe (Trace IO FormattedMessage) ->
  IO (Trace IO (TraceLabelPeer peer (TraceBlockFetchServerEvent blk)))
servedBlockLatest mbTrEKG =
  foldTraceM
    calculateServedBlockLatest
    emptyServedBlocks
    ( metricsFormatter
        (mkMetricsTracer mbTrEKG)
    )

calculateServedBlockLatest ::
  Monad m =>
  ServedBlock ->
  LoggingContext ->
  TraceLabelPeer peer (TraceBlockFetchServerEvent blk) ->
  m ServedBlock
calculateServedBlockLatest ServedBlock{..} _lc (TraceLabelPeer _ (TraceBlockFetchServerSendBlock p)) =
  case pointSlot p of
    Origin -> return $ ServedBlock maxSlotNo localUp servedBlocksLatest
    At slotNo ->
      case compare maxSlotNo slotNo of
        LT -> return $ ServedBlock slotNo (localUp + 1) (localUp + 1)
        GT -> return $ ServedBlock maxSlotNo localUp servedBlocksLatest
        EQ -> return $ ServedBlock maxSlotNo (localUp + 1) (localUp + 1)

--------------------------------------------------------------------------------
-- Gdd Tracer
--------------------------------------------------------------------------------

instance
  ( LogFormatting peer
  , HasHeader (Header blk)
  , ConvertRawHash (Header blk)
  ) =>
  LogFormatting (TraceGDDEvent peer blk)
  where
  forMachine dtal (TraceGDDDebug (GDDDebugInfo{..})) =
    mconcat $
      [ "kind" .= String "TraceGDDDebugInfo"
      , "losingPeers" .= toJSON (map (forMachine dtal) losingPeers)
      , "loeHead" .= forMachine dtal loeHead
      , "sgen" .= toJSON (unGenesisWindow sgen)
      ]
        <> do
          guard $ dtal >= DMaximum
          [ "bounds"
              .= toJSON
                ( map
                    ( \(peer, density) ->
                        Aeson.object
                          [ "kind" .= String "PeerDensityBound"
                          , "peer" .= forMachine dtal peer
                          , "densityBounds" .= forMachine dtal density
                          ]
                    )
                    bounds
                )
            , "curChain" .= forMachine dtal curChain
            , "candidates"
                .= toJSON
                  ( map
                      ( \(peer, frag) ->
                          Aeson.object
                            [ "kind" .= String "PeerCandidateFragment"
                            , "peer" .= forMachine dtal peer
                            , "candidateFragment" .= forMachine dtal frag
                            ]
                      )
                      candidates
                  )
            , "candidateSuffixes"
                .= toJSON
                  ( map
                      ( \(peer, frag) ->
                          Aeson.object
                            [ "kind" .= String "PeerCandidateSuffix"
                            , "peer" .= forMachine dtal peer
                            , "candidateSuffix" .= forMachine dtal frag
                            ]
                      )
                      candidateSuffixes
                  )
            ]
  forMachine dtal (TraceGDDDisconnected peers) =
    mconcat
      [ "kind" .= String "TraceGDDDisconnected"
      , "peers" .= toJSON (map (forMachine dtal) (toList peers))
      ]

instance MetaTrace (TraceGDDEvent peer blk) where
  namespaceFor _ = Namespace [] ["TraceGDDEvent"]

  severityFor _ _ = Just Debug

  documentFor _ = Just "The Genesis Density Disconnection governor has updated its state"

  allNamespaces = [Namespace [] ["TraceGDDEvent"]]

instance
  ( HasHeader (Header blk)
  , ConvertRawHash (Header blk)
  ) =>
  LogFormatting (DensityBounds blk)
  where
  forMachine dtal DensityBounds{..} =
    mconcat
      [ "kind" .= String "DensityBounds"
      , "clippedFragment" .= forMachine dtal clippedFragment
      , "offersMoreThanK" .= toJSON offersMoreThanK
      , "lowerBound" .= toJSON lowerBound
      , "upperBound" .= toJSON upperBound
      , "hasBlockAfter" .= toJSON hasBlockAfter
      , "latestSlot" .= toJSON (unSlotNo <$> withOriginToMaybe latestSlot)
      , "idling" .= toJSON idling
      ]

--------------------------------------------------------------------------------
-- SanityCheckIssue Tracer
--------------------------------------------------------------------------------

instance MetaTrace SanityCheckIssue where
  namespaceFor _ = Namespace [] ["SanityCheckIssue"]

  severityFor (Namespace _ ["SanityCheckIssue"]) _ = Just Error
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["SanityCheckIssue"]) =
    Just $
      mconcat
        [ "A sanity check on the node configuration found a suspicious setting at"
        , " startup. The `kind` field names the check that fired:"
        , " `InconsistentSecurityParam`, `SnapshotDelayRangeInverted`,"
        , " `SnapshotDelayRangeNegativeMinimum`, `SnapshotRateLimitDisabled`,"
        , " `SnapshotRateLimitSuspiciouslyLarge`, `SnapshotNumZero` or"
        , " `SnapshotIntervalNotDivisorOfEpoch`. These flag configurations that are"
        , " legal but almost certainly unintended; the node continues to run."
        ]
  documentFor _ = Nothing

  allNamespaces = [Namespace [] ["SanityCheckIssue"]]

instance LogFormatting SanityCheckIssue where
  forMachine _dtal (InconsistentSecurityParam e) =
    mconcat
      [ "kind" .= String "InconsistentSecurityParam"
      , "error" .= String (Text.pack $ show e)
      ]
  forMachine _dtal (SnapshotDelayRangeInverted mn mx) =
    mconcat
      [ "kind" .= String "SnapshotDelayRangeInverted"
      , "minimumDelay" .= show mn
      , "maximumDelay" .= show mx
      ]
  forMachine _dtal (SnapshotDelayRangeNegativeMinimum mn) =
    mconcat
      [ "kind" .= String "SnapshotDelayRangeNegativeMinimum"
      , "minimumDelay" .= show mn
      ]
  forMachine _dtal SnapshotRateLimitDisabled =
    mconcat
      [ "kind" .= String "SnapshotRateLimitDisabled"
      ]
  forMachine _dtal (SnapshotRateLimitSuspiciouslyLarge rl) =
    mconcat
      [ "kind" .= String "SnapshotRateLimitSuspiciouslyLarge"
      , "rateLimit" .= show rl
      ]
  forMachine _dtal SnapshotNumZero =
    mconcat
      [ "kind" .= String "SnapshotNumZero"
      ]
  forMachine _dtal (SnapshotIntervalNotDivisorOfEpoch interval) =
    mconcat
      [ "kind" .= String "SnapshotIntervalNotDivisorOfEpoch"
      , "interval" .= toJSON interval
      ]
  forHuman = Text.pack . displayException

--------------------------------------------------------------------------------
-- TxSubmissionServer Tracer
--------------------------------------------------------------------------------

instance LogFormatting (TraceLocalTxSubmissionServerEvent blk) where
  forMachine _dtal (TraceReceivedTx _gtx) =
    mconcat ["kind" .= String "ReceivedTx"]

instance MetaTrace (TraceLocalTxSubmissionServerEvent blk) where
  namespaceFor TraceReceivedTx{} =
    Namespace [] ["ReceivedTx"]

  severityFor (Namespace _ ["ReceivedTx"]) _ =
    Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["ReceivedTx"]) =
    Just
      "A transaction was received."
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["ReceivedTx"]
    ]

--------------------------------------------------------------------------------
-- Mempool Tracer
--------------------------------------------------------------------------------

txsMempoolTimeoutSoftCounterName :: Text.Text
txsMempoolTimeoutSoftCounterName = "txsMempoolTimeoutSoft"

txsSyncDurationTotalCounterName :: Text.Text
txsSyncDurationTotalCounterName = "txsSyncDurationTotal"

impliesMempoolTimeoutSoft :: TraceEventMempool blk -> Bool
impliesMempoolTimeoutSoft = \case
  TraceMempoolRejectedTx _tx _txApplyErr details _mpSz ->
    case details of
      MempoolRejectedByTimeoutSoft{} -> True
      MempoolRejectedByLedger -> False
  _ -> False

instance
  ( LogFormatting (ApplyTxErr blk)
  , LogFormatting (GenTx blk)
  , ConvertTxId blk
  , LedgerSupportsMempool blk
  , ConvertRawHash blk
  ) =>
  LogFormatting (TraceEventMempool blk)
  where
  forMachine dtal (TraceMempoolAddedTx tx _mpSzBefore mpSzAfter) =
    mconcat
      [ "kind" .= String "TraceMempoolAddedTx"
      , "tx" .= forMachine dtal (txForgetValidated tx)
      , "mempoolSize" .= forMachine dtal mpSzAfter
      ]
  forMachine dtal (TraceMempoolRejectedTx tx txApplyErr details mpSz) =
    mconcat $
      [ "kind" .= String "TraceMempoolRejectedTx"
      , "tx" .= forMachine dtal tx
      , "mempoolSize" .= forMachine dtal mpSz
      , "errdetails" .= jsonMempoolRejectionDetails details
      ]
        <> if dtal < DDetailed
          then []
          else
            [ "err" .= forMachine dtal txApplyErr
            ]
  forMachine dtal (TraceMempoolRemoveTxs txs mpSz) =
    mconcat
      [ "kind" .= String "TraceMempoolRemoveTxs"
      , "txs"
          .= map
            ( \(tx, err) ->
                Aeson.object $
                  [ "tx" .= forMachine dtal tx
                  ]
                    <> [ "err" .= forMachine dtal err
                       | dtal >= DDetailed
                       ]
            )
            txs
      , "mempoolSize" .= forMachine dtal mpSz
      ]
  forMachine dtal (TraceMempoolManuallyRemovedTxs txs0 txs1 mpSz) =
    mconcat
      [ "kind" .= String "TraceMempoolManuallyRemovedTxs"
      , "txsRemoved" .= map (String . renderTxIdForDetails dtal) (toList txs0)
      , "txsInvalidated" .= map (forMachine dtal) txs1
      , "mempoolSize" .= forMachine dtal mpSz
      ]
  forMachine dtal (TraceMempoolSyncNotNeeded t) =
    mconcat
      [ "kind" .= String "TraceMempoolSyncNotNeeded"
      , "tip" .= forMachine dtal t
      ]
  forMachine dtal (TraceMempoolAttemptingAdd tx) =
    mconcat
      [ "kind" .= String "TraceMempoolAttemptingAdd"
      , "tx" .= forMachine dtal tx
      ]
  forMachine _dtal (TraceMempoolSynced et) =
    mconcat
      [ "kind" .= String "TraceMempoolSynced"
      , "enclosingTime" .= enclosingValue et
      ]
  forMachine _dtal TraceMempoolTipMovedBetweenSTMBlocks =
    mconcat
      [ "kind" .= String "TraceMempoolTipMovedBetweenSTMBlocks"
      ]
  forMachine _dtal (TraceGetSnapshotFor timeLimit slotNo stHash duration (steps, done)) =
    mconcat
      [ "kind" .= String "TraceGetSnapshotFor"
      , "timeLimit" .= timeLimit
      , "slot" .= toJSON (unSlotNo slotNo)
      , "ledgerState" .= String (renderChainHash @blk (renderHeaderHash (Proxy @blk)) stHash)
      , "duration" .= duration
      , "steps" .= steps
      , "done" .= String (Text.pack (show done))
      ]
  forMachine _dtal (TraceMempoolCapacityChanged capBefore capAfter) =
    mconcat
      [ "kind" .= String "TraceMempoolCapacityChanged"
      , "capacityBefore" .= jsonTxMeasure capBefore
      , "capacityAfter" .= jsonTxMeasure capAfter
      ]

  asMetrics (TraceMempoolAddedTx _tx _mpSzBefore mpSz) =
    [ IntM "txsInMempool" (fromIntegral $ msNumTxs mpSz)
    , IntM "mempoolBytes" (fromIntegral . unByteSize32 . msNumBytes $ mpSz)
    ]
  asMetrics ev@(TraceMempoolRejectedTx _tx _txApplyErr _details mpSz) =
    [ IntM "txsInMempool" (fromIntegral $ msNumTxs mpSz)
    , IntM "mempoolBytes" (fromIntegral . unByteSize32 . msNumBytes $ mpSz)
    ]
      ++ [ CounterM txsMempoolTimeoutSoftCounterName Nothing
         | impliesMempoolTimeoutSoft ev
         ]
  asMetrics (TraceMempoolRemoveTxs txs mpSz) =
    [ IntM "txsInMempool" (fromIntegral $ msNumTxs mpSz)
    , IntM "mempoolBytes" (fromIntegral . unByteSize32 . msNumBytes $ mpSz)
    , CounterM "txsProcessedNum" (Just (length txs))
    ]
  asMetrics (TraceMempoolManuallyRemovedTxs _txs _txs1 mpSz) =
    [ IntM "txsInMempool" (fromIntegral $ msNumTxs mpSz)
    , IntM "mempoolBytes" (fromIntegral . unByteSize32 . msNumBytes $ mpSz)
    ]
  asMetrics (TraceMempoolSynced (FallingEdgeWith duration)) =
    let durationMs = round (1000 * duration) :: Integer
     in [ IntM "txsSyncDuration" durationMs
        , CounterM txsSyncDurationTotalCounterName (Just (fromIntegral durationMs))
        ]
  asMetrics (TraceMempoolSynced RisingEdge) = []
  asMetrics (TraceGetSnapshotFor _timeLimit _slot _stHash duration (stepCount, doneType)) =
    [ IntM "mempoolGetSnapshotForLastDuration" (round (1000 * duration))
    , IntM "mempoolGetSnapshotForLastStepCount" (fromIntegral stepCount)
    , case doneType of
        TimeoutReached -> CounterM "mempoolGetSnapshotForTimeoutReachedCount" Nothing
        EndReached -> CounterM "mempoolGetSnapshotForEndReachedCount" Nothing
    ]
  asMetrics TraceMempoolSyncNotNeeded{} = []
  asMetrics TraceMempoolAttemptingAdd{} = []
  asMetrics TraceMempoolTipMovedBetweenSTMBlocks{} = []
  asMetrics TraceMempoolCapacityChanged{} = []

jsonTxMeasure :: (TxMeasurePhase1Metrics m, TxMeasurePhase2Metrics m) => m -> Value
jsonTxMeasure m =
  Aeson.object
    [ "txSizeBytes" .= unByteSize32 (txMeasureMetricTxSizeBytes m)
    , "exUnitsMemory" .= txMeasureMetricExUnitsMemory m
    , "exUnitsSteps" .= txMeasureMetricExUnitsSteps m
    , "refScriptsSizeBytes" .= unByteSize32 (txMeasureMetricRefScriptsSizeBytes m)
    ]

jsonTxEbMeasure :: TxEbMeasureByteSize msr => msr -> Aeson.Object
jsonTxEbMeasure m =
  "txReferencesSize" .= unByteSize32 (txEbMeasureByteSize m)

jsonEb :: EndorserBlock -> Aeson.Object
jsonEb eb =
  mconcat
    [ "hash" .= String (Crypto.hashToTextAsHex $ endorserBlockHash eb)
    , "references" .= length (endorserBlockReferences eb)
    , "size" .= encodeEndorserBlockSize eb
    ]

instance LogFormatting MempoolSize where
  forMachine _dtal MempoolSize{msNumTxs, msNumBytes} =
    mconcat
      [ "numTxs" .= msNumTxs
      , "bytes" .= unByteSize32 msNumBytes
      ]

instance MetaTrace (TraceEventMempool blk) where
  namespaceFor TraceMempoolAddedTx{} = Namespace [] ["AddedTx"]
  namespaceFor TraceMempoolRejectedTx{} = Namespace [] ["RejectedTx"]
  namespaceFor TraceMempoolRemoveTxs{} = Namespace [] ["RemoveTxs"]
  namespaceFor TraceMempoolManuallyRemovedTxs{} = Namespace [] ["ManuallyRemovedTxs"]
  namespaceFor TraceMempoolSynced{} = Namespace [] ["Synced"]
  namespaceFor TraceGetSnapshotFor{} = Namespace [] ["GetSnapshotFor"]
  namespaceFor TraceMempoolSyncNotNeeded{} = Namespace [] ["SyncNotNeeded"]
  namespaceFor TraceMempoolAttemptingAdd{} = Namespace [] ["AttemptAdd"]
  namespaceFor TraceMempoolTipMovedBetweenSTMBlocks{} = Namespace [] ["TipMovedBetweenSTMBlocks"]
  namespaceFor TraceMempoolCapacityChanged{} = Namespace [] ["CapacityChanged"]

  severityFor (Namespace _ ["AddedTx"]) _ = Just Info
  severityFor (Namespace _ ["RejectedTx"]) _ = Just Info
  severityFor (Namespace _ ["RemoveTxs"]) _ = Just Info
  severityFor (Namespace _ ["Synced"]) _ = Just Debug
  severityFor (Namespace _ ["GetSnapshotFor"]) _ = Just Debug
  severityFor (Namespace _ ["ManuallyRemovedTxs"]) _ = Just Warning
  severityFor (Namespace _ ["SyncNotNeeded"]) _ = Just Debug
  severityFor (Namespace _ ["AttemptAdd"]) _ = Just Debug
  severityFor (Namespace [] ["TipMovedBetweenSTMBlocks"]) _ = Just Debug
  severityFor (Namespace _ ["CapacityChanged"]) _ = Just Debug
  severityFor _ _ = Nothing

  metricsDocFor (Namespace _ ["AddedTx"]) =
    [ ("txsInMempool", "Transactions in mempool")
    , ("mempoolBytes", "Byte size of the mempool")
    ]
  metricsDocFor (Namespace _ ["RejectedTx"]) =
    [ ("txsInMempool", "Transactions in mempool")
    , ("mempoolBytes", "Byte size of the mempool")
    , (txsMempoolTimeoutSoftCounterName, "Transactions that soft timed out in mempool")
    ]
  metricsDocFor (Namespace _ ["RemoveTxs"]) =
    [ ("txsInMempool", "Transactions in mempool")
    , ("mempoolBytes", "Byte size of the mempool")
    ]
  metricsDocFor (Namespace _ ["ManuallyRemovedTxs"]) =
    [ ("txsInMempool", "Transactions in mempool")
    , ("mempoolBytes", "Byte size of the mempool")
    , ("txsProcessedNum", "")
    ]
  metricsDocFor (Namespace _ ["Synced"]) =
    [ ("txsSyncDuration", "Latest time to sync the mempool in ms after block adoption")
    ,
      ( txsSyncDurationTotalCounterName
      , "Cumulative time spent syncing the mempool in ms after block adoption"
      )
    ]
  metricsDocFor (Namespace _ ["GetSnapshotFor"]) =
    [ ("mempoolGetSnapshotForLastDuration", "Latest time to compute a mempool snapshot for forging in ms")
    ,
      ( "mempoolGetSnapshotForLastStepCount"
      , "Number of reapplication steps of the latest mempool snapshot"
      )
    ,
      ( "mempoolGetSnapshotForEndReachedCount"
      , "Number of computed mempool snapshots that reapplied every transaction within the time limit"
      )
    ,
      ( "mempoolGetSnapshotForTimeoutReachedCount"
      , "Number of computed mempool snapshots cut short by the time limit, holding only a prefix of the mempool"
      )
    ]
  metricsDocFor _ = []

  documentFor (Namespace _ ["AddedTx"]) =
    Just
      "New, valid transaction that was added to the Mempool."
  documentFor (Namespace _ ["RejectedTx"]) =
    Just $
      mconcat
        [ "New, invalid transaction that was rejected and thus not added to"
        , " the Mempool."
        ]
  documentFor (Namespace _ ["RemoveTxs"]) =
    Just $
      mconcat
        [ "Previously valid transactions that are no longer valid because of"
        , " changes in the ledger state. These transactions have been removed"
        , " from the Mempool."
        ]
  documentFor (Namespace _ ["ManuallyRemovedTxs"]) =
    Just
      "Transactions that have been manually removed from the Mempool."
  documentFor (Namespace _ ["SyncNotNeeded"]) =
    Just
      "The mempool and the LedgerDB are in sync already."
  documentFor (Namespace _ ["Synced"]) =
    Just
      "The mempool and the LedgerDB are syncing or in sync depending on the argument on the trace."
  documentFor (Namespace _ ["GetSnapshotFor"]) =
    Just $
      mconcat
        [ "A mempool snapshot for forging has been computed by reapplying the"
        , " mempool's transactions under a time limit. When the time limit cut"
        , " the reapplication short, the forged block draws from a prefix of the"
        , " mempool."
        ]
  documentFor (Namespace _ ["AttemptAdd"]) =
    Just
      "Mempool is about to try to validate and add a transaction."
  documentFor (Namespace _ ["TipMovedBetweenSTMBlocks"]) =
    Just
      "LedgerDB moved to an alternative fork between two reads during re-sync."
  documentFor (Namespace _ ["CapacityChanged"]) =
    Just
      "The mempool capacity has changed when re-syncing the mempool to the latest tip"
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["AddedTx"]
    , Namespace [] ["RejectedTx"]
    , Namespace [] ["RemoveTxs"]
    , Namespace [] ["ManuallyRemovedTxs"]
    , Namespace [] ["Synced"]
    , Namespace [] ["GetSnapshotFor"]
    , Namespace [] ["SyncNotNeeded"]
    , Namespace [] ["AttemptAdd"]
    , Namespace [] ["TipMovedBetweenSTMBlocks"]
    , Namespace [] ["CapacityChanged"]
    ]

--------------------------------------------------------------------------------
-- ForgeEvent Tracer
--------------------------------------------------------------------------------

instance
  ( tx ~ GenTx blk
  , ConvertRawHash blk
  , GetHeader blk
  , HasHeader blk
  , HasKESInfo blk
  , HasTxId (GenTx blk)
  , LedgerSupportsProtocol blk
  , LedgerSupportsMempool blk
  , SerialiseNodeToNodeConstraints blk
  , Show (ForgeStateUpdateError blk)
  , Show (CannotForge blk)
  , Show (TxId (GenTx blk))
  , Show (PerasError blk)
  , LogFormatting (CannotForge blk)
  , LogFormatting (ExtValidationError blk)
  , LogFormatting (ForgeStateUpdateError blk)
  ) =>
  LogFormatting (TraceForgeEvent blk)
  where
  forMachine _dtal (TraceStartLeadershipCheck slotNo currentSlot) =
    mconcat
      [ "kind" .= String "TraceStartLeadershipCheck"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "currentSlot" .= toJSON (unSlotNo currentSlot)
      ]
  forMachine dtal (TraceSlotIsImmutable slotNo tipPoint tipBlkNo) =
    mconcat
      [ "kind" .= String "TraceSlotIsImmutable"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "tip" .= renderPointForDetails dtal tipPoint
      , "tipBlockNo" .= toJSON (unBlockNo tipBlkNo)
      ]
  forMachine _dtal (TraceBlockFromFuture currentSlot tip) =
    mconcat
      [ "kind" .= String "TraceBlockFromFuture"
      , "current slot" .= toJSON (unSlotNo currentSlot)
      , "tip" .= toJSON (unSlotNo tip)
      ]
  forMachine _dtal (TraceNoLedgerState slotNo _pt) =
    mconcat
      [ "kind" .= String "TraceNoLedgerState"
      , "slot" .= toJSON (unSlotNo slotNo)
      ]
  forMachine _dtal (TraceLedgerState slotNo _pt) =
    mconcat
      [ "kind" .= String "TraceLedgerState"
      , "slot" .= toJSON (unSlotNo slotNo)
      ]
  forMachine dtal (TraceForgeStateUpdateError slotNo reason) =
    mconcat
      [ "kind" .= String "TraceForgeStateUpdateError"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "reason" .= forMachine dtal reason
      ]
  forMachine dtal (TraceNodeCannotForge slotNo reason) =
    mconcat
      [ "kind" .= String "TraceNodeCannotForge"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "reason" .= forMachine dtal reason
      ]
  forMachine _dtal (TraceNodeNotLeader slotNo) =
    mconcat
      [ "kind" .= String "TraceNodeNotLeader"
      , "slot" .= toJSON (unSlotNo slotNo)
      ]
  forMachine _dtal (TraceNodeIsLeader slotNo) =
    mconcat
      [ "kind" .= String "TraceNodeIsLeader"
      , "slot" .= toJSON (unSlotNo slotNo)
      ]
  forMachine dtal (TraceForgeTickedLedgerState slotNo prevPt) =
    mconcat
      [ "kind" .= String "TraceForgeTickedLedgerState"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "prev" .= renderPointForDetails dtal prevPt
      ]
  forMachine dtal (TraceForgingMempoolSnapshot slotNo prevPt mpHash mpSlot) =
    mconcat
      [ "kind" .= String "TraceForgingMempoolSnapshot"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "prev" .= renderPointForDetails dtal prevPt
      , "mempoolHash" .= String (renderChainHash @blk (renderHeaderHash (Proxy @blk)) mpHash)
      , "mempoolSlot" .= toJSON (unSlotNo mpSlot)
      ]
  forMachine _dtal (TraceForgedBlock slotNo _ blk rbMeasure certified) =
    mconcat
      [ "kind" .= String "TraceForgedBlock"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "block" .= String (renderHeaderHash (Proxy @blk) $ blockHash blk)
      , "blockNo" .= toJSON (unBlockNo $ blockNo blk)
      , "blockPrev"
          .= String
            ( renderChainHash
                @blk
                (renderHeaderHash (Proxy @blk))
                $ blockPrevHash blk
            )
      , "measure" .= jsonTxMeasure rbMeasure
      , foldMap (\ebHash -> "certifiedEndorserBlock" .= String (Crypto.hashToTextAsHex ebHash)) certified
      ]
  forMachine _dtal (TraceNotCertifiable slotNo notCertifiable) =
    mconcat
      [ "kind" .= String "TraceNotCertifiable"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "reason" .= String (showT notCertifiable)
      ]
  forMachine _dtal (TraceStartPreparing slotNo tip) =
    mconcat
      [ "kind" .= String "TraceStartPreparing"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "tip" .= String (renderPoint tip)
      ]
  forMachine _dtal (TracePreparedTxs slotNo txs) =
    mconcat
      [ "kind" .= String "TracePreparedTxs"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "rankingBlockTxs" .= length (rankingBlockTxs txs)
      , "endorserBlockTxs" .= length (endorserBlockTxs txs)
      , "partial" .= transactionsPartial txs
      ]
  forMachine _dtal (TraceStartForgePrepared slotNo) =
    mconcat
      [ "kind" .= String "TraceStartForgePrepared"
      , "slot" .= toJSON (unSlotNo slotNo)
      ]
  forMachine _dtal (TraceStartForgeUnprepared slotNo) =
    mconcat
      [ "kind" .= String "TraceStartForgeUnprepared"
      , "slot" .= toJSON (unSlotNo slotNo)
      ]
  forMachine _dtal (TraceNoLeiosCert announcingPoint) =
    mconcat
      [ "kind" .= String "TraceNoLeiosCert"
      , "announcingBlock" .= String (renderRealPoint announcingPoint)
      ]
  forMachine _dtal (TraceNoEndorserBlock point) =
    mconcat
      [ "kind" .= String "TraceNoEndorserBlock"
      , "slot" .= toJSON (unSlotNo (pointSlotNo point))
      , "endorserBlock" .= String (Crypto.hashToTextAsHex (pointEbHash point))
      ]
  forMachine _dtal (TraceEndorserBlockNotApplicable point err) =
    mconcat
      [ "kind" .= String "TraceEndorserBlockNotApplicable"
      , "slot" .= toJSON (unSlotNo (pointSlotNo point))
      , "endorserBlock" .= String (Crypto.hashToTextAsHex (pointEbHash point))
      , "error" .= String (showT err)
      ]
  forMachine _dtal (TraceEndorserBlockCutShort point) =
    mconcat
      [ "kind" .= String "TraceEndorserBlockCutShort"
      , "slot" .= toJSON (unSlotNo (pointSlotNo point))
      , "endorserBlock" .= String (Crypto.hashToTextAsHex (pointEbHash point))
      ]
  forMachine _dtal (TraceCertifying point) =
    mconcat
      [ "kind" .= String "TraceCertifying"
      , "slot" .= toJSON (unSlotNo (pointSlotNo point))
      , "endorserBlock" .= String (Crypto.hashToTextAsHex (pointEbHash point))
      ]
  forMachine _dtal (TraceForgedEndorserBlock slotNo rbHash eb ebMeasure) =
    mconcat
      [ "kind" .= String "TraceForgedEndorserBlock"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "rankingBlock" .= String (renderHeaderHash (Proxy @blk) rbHash)
      , "endorserBlock" .= jsonEb eb
      , "measure" .= jsonTxMeasure (mempoolEbReservation (Proxy @blk) ebMeasure)
      ]
      <> jsonTxEbMeasure ebMeasure
  forMachine _dtal (TraceDidntAdoptBlock slotNo _) =
    mconcat
      [ "kind" .= String "TraceDidntAdoptBlock"
      , "slot" .= toJSON (unSlotNo slotNo)
      ]
  forMachine dtal (TraceForgedInvalidBlock slotNo _ reason) =
    mconcat
      [ "kind" .= String "TraceForgedInvalidBlock"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "reason" .= forMachine dtal reason
      ]
  forMachine DDetailed (TraceAdoptedBlock slotNo blk txs) =
    mconcat
      [ "kind" .= String "TraceAdoptedBlock"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "blockHash"
          .= renderHeaderHashForDetails
            (Proxy @blk)
            DDetailed
            (blockHash blk)
      , "blockSize" .= toJSON (getSizeInBytes $ estimateBlockSize (getHeader blk))
      , "txIds" .= toJSON (map (show . txId . txForgetValidated) txs)
      ]
  forMachine dtal (TraceAdoptedBlock slotNo blk _txs) =
    mconcat
      [ "kind" .= String "TraceAdoptedBlock"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "blockHash"
          .= renderHeaderHashForDetails
            (Proxy @blk)
            dtal
            (blockHash blk)
      , "blockSize" .= toJSON (getSizeInBytes $ estimateBlockSize (getHeader blk))
      ]
  forMachine dtal (TraceAdoptionThreadDied slotNo blk) =
    mconcat
      [ "kind" .= String "TraceAdoptionThreadDied"
      , "slot" .= toJSON (unSlotNo slotNo)
      , "blockHash"
          .= renderHeaderHashForDetails
            (Proxy @blk)
            dtal
            (blockHash blk)
      , "blockSize" .= toJSON (getSizeInBytes $ estimateBlockSize (getHeader blk))
      ]

  forHuman (TraceStartLeadershipCheck slotNo currentSlot) =
    "Checking for leadership in slot "
      <> showT (unSlotNo slotNo)
      <> ", current slot "
      <> showT (unSlotNo currentSlot)
  forHuman (TraceSlotIsImmutable slotNo immutableTipPoint immutableTipBlkNo) =
    "Couldn't forge block because current slot is immutable: "
      <> "immutable tip: "
      <> renderPointAsPhrase immutableTipPoint
      <> ", immutable tip block no: "
      <> showT (unBlockNo immutableTipBlkNo)
      <> ", current slot: "
      <> showT (unSlotNo slotNo)
  forHuman (TraceBlockFromFuture currentSlot tipSlot) =
    "Couldn't forge block because current tip is in the future: "
      <> "current tip slot: "
      <> showT (unSlotNo tipSlot)
      <> ", current slot: "
      <> showT (unSlotNo currentSlot)
  forHuman (TraceNoLedgerState slotNo pt) =
    "Could not obtain ledger state for point "
      <> renderPointAsPhrase pt
      <> ", current slot: "
      <> showT (unSlotNo slotNo)
  forHuman (TraceLedgerState slotNo pt) =
    "Obtained a ledger state for point "
      <> renderPointAsPhrase pt
      <> ", current slot: "
      <> showT (unSlotNo slotNo)
  forHuman (TraceForgeStateUpdateError slotNo reason) =
    "Updating the forge state in slot "
      <> showT (unSlotNo slotNo)
      <> " failed because: "
      <> showT reason
  forHuman (TraceNodeCannotForge slotNo reason) =
    "We are the leader in slot "
      <> showT (unSlotNo slotNo)
      <> ", but we cannot forge because: "
      <> showT reason
  forHuman (TraceNodeNotLeader slotNo) =
    "Not leading slot " <> showT (unSlotNo slotNo)
  forHuman (TraceNodeIsLeader slotNo) =
    "Leading slot " <> showT (unSlotNo slotNo)
  forHuman (TraceForgeTickedLedgerState slotNo prevPt) =
    "While forging in slot "
      <> showT (unSlotNo slotNo)
      <> " we ticked the ledger state ahead from "
      <> renderPointAsPhrase prevPt
  forHuman (TraceForgingMempoolSnapshot slotNo prevPt mpHash mpSlot) =
    "While forging in slot "
      <> showT (unSlotNo slotNo)
      <> " we acquired a mempool snapshot valid against "
      <> renderPointAsPhrase prevPt
      <> " from a mempool that was prepared for "
      <> renderChainHash @blk (renderHeaderHash (Proxy @blk)) mpHash
      <> " ticked to slot "
      <> showT (unSlotNo mpSlot)
  forHuman (TraceForgedBlock slotNo _ _ _ certified) =
    "Forged block in slot "
      <> showT (unSlotNo slotNo)
      <> foldMap (\ebHash -> " that certifies endorser block " <> Crypto.hashToTextAsHex ebHash) certified
  forHuman (TraceNotCertifiable slotNo notCertifiable) =
    "The block in slot "
      <> showT (unSlotNo slotNo)
      <> " cannot certify an endorser block: "
      <> showT notCertifiable
  forHuman (TraceStartPreparing slotNo tip) =
    "Preparing the block for slot " <> showT (unSlotNo slotNo) <> " on " <> renderPointAsPhrase tip
  forHuman (TracePreparedTxs slotNo txs) =
    "Prepared the block for slot "
      <> showT (unSlotNo slotNo)
      <> " with "
      <> showT (length (rankingBlockTxs txs))
      <> " transactions and its endorser block with "
      <> showT (length (endorserBlockTxs txs))
      <> (if transactionsPartial txs then ", cut short by the time limit" else "")
  forHuman (TraceStartForgePrepared slotNo) =
    "Forging the block prepared for slot " <> showT (unSlotNo slotNo)
  forHuman (TraceStartForgeUnprepared slotNo) =
    "No block prepared for slot "
      <> showT (unSlotNo slotNo)
      <> ", forging one that certifies and announces nothing"
  forHuman (TraceNoLeiosCert announcingPoint) =
    "Not certifying the endorser block announced by "
      <> renderRealPointAsPhrase announcingPoint
      <> ", because the node did not aggregate a quorum of votes for it before"
      <> " the vote deadline"
  forHuman (TraceNoEndorserBlock point) =
    "Not certifying the endorser block "
      <> Text.pack (prettyLeiosPoint point)
      <> ", because the node does not hold its closure"
  forHuman (TraceEndorserBlockNotApplicable point err) =
    "Not certifying the endorser block "
      <> Text.pack (prettyLeiosPoint point)
      <> ", because its closure does not apply: "
      <> showT err
  forHuman (TraceEndorserBlockCutShort point) =
    "Certifying the endorser block "
      <> Text.pack (prettyLeiosPoint point)
      <> " without transactions, because applying its closure ran into the slot"
  forHuman (TraceCertifying point) =
    "Certifying the endorser block "
      <> Text.pack (prettyLeiosPoint point)
      <> ", whose closure applied"
  forHuman (TraceForgedEndorserBlock slotNo rbHash eb _) =
    "Forged endorser block in slot "
      <> showT (unSlotNo slotNo)
      <> ": "
      <> Crypto.hashToTextAsHex (endorserBlockHash eb)
      <> " on top of "
      <> renderHeaderHash (Proxy @blk) rbHash
  forHuman (TraceDidntAdoptBlock slotNo _) =
    "Didn't adopt forged block in slot " <> showT (unSlotNo slotNo)
  forHuman (TraceForgedInvalidBlock slotNo _ reason) =
    "Forged invalid block in slot "
      <> showT (unSlotNo slotNo)
      <> ", reason: "
      <> showT reason
  forHuman (TraceAdoptedBlock slotNo blk _txs) =
    "Adopted block forged in slot "
      <> showT (unSlotNo slotNo)
      <> ": "
      <> renderHeaderHash (Proxy @blk) (blockHash blk)
  forHuman (TraceAdoptionThreadDied slotNo blk) =
    "Adoption thread died in slot "
      <> showT (unSlotNo slotNo)
      <> ": "
      <> renderHeaderHash (Proxy @blk) (blockHash blk)

  asMetrics (TraceForgeStateUpdateError slot reason) =
    IntM "Forge.StateUpdateError" (fromIntegral $ unSlotNo slot)
      : ( case getKESInfo (Proxy @blk) reason of
            Nothing -> []
            Just kesInfo ->
              [ IntM
                  "operationalCertificateStartKESPeriod"
                  (fromIntegral . unKESPeriod . HotKey.kesStartPeriod $ kesInfo)
              , IntM
                  "operationalCertificateExpiryKESPeriod"
                  (fromIntegral . unKESPeriod . HotKey.kesEndPeriod $ kesInfo)
              , IntM
                  "currentKESPeriod"
                  0
              , IntM
                  "remainingKESPeriods"
                  0
              ]
        )
  asMetrics (TraceStartLeadershipCheck _slot _currentSlot) =
    [CounterM "Forge.about-to-lead" Nothing]
  asMetrics (TraceSlotIsImmutable _slot _tipPoint _tipBlkNo) =
    [CounterM "Forge.slot-is-immutable" Nothing]
  asMetrics (TraceBlockFromFuture _slot _slotNo) =
    [CounterM "Forge.block-from-future" Nothing]
  asMetrics (TraceNoLedgerState _slot _) =
    [CounterM "Forge.could-not-forge" Nothing]
  asMetrics (TraceLedgerState _ _) = []
  asMetrics (TraceNodeCannotForge _slot _reason) =
    [CounterM "Forge.could-not-forge" Nothing]
  asMetrics (TraceNodeNotLeader _slot) =
    [CounterM "Forge.node-not-leader" Nothing]
  asMetrics (TraceNodeIsLeader _slot) =
    [CounterM "Forge.node-is-leader" Nothing]
  asMetrics TraceForgeTickedLedgerState{} = []
  asMetrics TraceForgingMempoolSnapshot{} = []
  asMetrics (TraceForgedBlock slot _ _ _ _) =
    [ IntM "forgedSlotLast" (fromIntegral $ unSlotNo slot)
    , CounterM "Forge.forged" Nothing
    ]
  asMetrics TraceNotCertifiable{} = []
  asMetrics TraceStartPreparing{} = []
  asMetrics TracePreparedTxs{} = []
  asMetrics TraceStartForgePrepared{} = []
  asMetrics TraceStartForgeUnprepared{} = []
  asMetrics TraceNoLeiosCert{} = []
  asMetrics TraceNoEndorserBlock{} = []
  asMetrics TraceEndorserBlockNotApplicable{} = []
  asMetrics TraceEndorserBlockCutShort{} = []
  asMetrics TraceCertifying{} = []
  asMetrics TraceForgedEndorserBlock{} = []
  asMetrics (TraceDidntAdoptBlock _slot _) =
    [CounterM "Forge.didnt-adopt" Nothing]
  asMetrics (TraceForgedInvalidBlock _slot _ _) =
    [CounterM "Forge.forged-invalid" Nothing]
  asMetrics (TraceAdoptedBlock _slot _ _) =
    [CounterM "Forge.adopted" Nothing]
  asMetrics (TraceAdoptionThreadDied _slot _) =
    [CounterM "Forge.adoption-thread-died" Nothing]

instance MetaTrace (TraceForgeEvent blk) where
  namespaceFor TraceStartLeadershipCheck{} =
    Namespace [] ["StartLeadershipCheck"]
  namespaceFor TraceSlotIsImmutable{} =
    Namespace [] ["SlotIsImmutable"]
  namespaceFor TraceBlockFromFuture{} =
    Namespace [] ["BlockFromFuture"]
  namespaceFor TraceNoLedgerState{} =
    Namespace [] ["NoLedgerState"]
  namespaceFor TraceLedgerState{} =
    Namespace [] ["LedgerState"]
  namespaceFor TraceForgeStateUpdateError{} =
    Namespace [] ["ForgeStateUpdateError"]
  namespaceFor TraceNodeCannotForge{} =
    Namespace [] ["NodeCannotForge"]
  namespaceFor TraceNodeNotLeader{} =
    Namespace [] ["NodeNotLeader"]
  namespaceFor TraceNodeIsLeader{} =
    Namespace [] ["NodeIsLeader"]
  namespaceFor TraceForgeTickedLedgerState{} =
    Namespace [] ["ForgeTickedLedgerState"]
  namespaceFor TraceForgingMempoolSnapshot{} =
    Namespace [] ["ForgingMempoolSnapshot"]
  namespaceFor TraceForgedBlock{} =
    Namespace [] ["ForgedBlock"]
  namespaceFor TraceNotCertifiable{} =
    Namespace [] ["NotCertifiable"]
  namespaceFor TraceStartPreparing{} =
    Namespace [] ["StartPreparing"]
  namespaceFor TracePreparedTxs{} =
    Namespace [] ["PreparedTxs"]
  namespaceFor TraceStartForgePrepared{} =
    Namespace [] ["StartForgePrepared"]
  namespaceFor TraceStartForgeUnprepared{} =
    Namespace [] ["StartForgeUnprepared"]
  namespaceFor TraceNoLeiosCert{} =
    Namespace [] ["NoLeiosCert"]
  namespaceFor TraceNoEndorserBlock{} =
    Namespace [] ["NoEndorserBlock"]
  namespaceFor TraceEndorserBlockNotApplicable{} =
    Namespace [] ["EndorserBlockNotApplicable"]
  namespaceFor TraceEndorserBlockCutShort{} =
    Namespace [] ["EndorserBlockCutShort"]
  namespaceFor TraceCertifying{} =
    Namespace [] ["Certifying"]
  namespaceFor TraceForgedEndorserBlock{} =
    Namespace [] ["ForgedEndorserBlock"]
  namespaceFor TraceDidntAdoptBlock{} =
    Namespace [] ["DidntAdoptBlock"]
  namespaceFor TraceForgedInvalidBlock{} =
    Namespace [] ["ForgedInvalidBlock"]
  namespaceFor TraceAdoptedBlock{} =
    Namespace [] ["AdoptedBlock"]
  namespaceFor TraceAdoptionThreadDied{} =
    Namespace [] ["AdoptionThreadDied"]

  severityFor (Namespace _ ["StartLeadershipCheck"]) _ = Just Info
  severityFor (Namespace _ ["SlotIsImmutable"]) _ = Just Error
  severityFor (Namespace _ ["BlockFromFuture"]) _ = Just Error
  severityFor (Namespace _ ["NoLedgerState"]) _ = Just Error
  severityFor (Namespace _ ["LedgerState"]) _ = Just Debug
  severityFor (Namespace _ ["ForgeStateUpdateError"]) _ = Just Critical
  severityFor (Namespace _ ["NodeCannotForge"]) _ = Just Error
  severityFor (Namespace _ ["NodeNotLeader"]) _ = Just Info
  severityFor (Namespace _ ["NodeIsLeader"]) _ = Just Info
  severityFor (Namespace _ ["ForgeTickedLedgerState"]) _ = Just Debug
  severityFor (Namespace _ ["ForgingMempoolSnapshot"]) _ = Just Debug
  severityFor (Namespace _ ["ForgedBlock"]) _ = Just Info
  severityFor (Namespace _ ["NotCertifiable"]) _ = Just Debug
  severityFor (Namespace _ ["StartPreparing"]) _ = Just Info
  severityFor (Namespace _ ["PreparedTxs"]) _ = Just Info
  severityFor (Namespace _ ["StartForgePrepared"]) _ = Just Info
  severityFor (Namespace _ ["StartForgeUnprepared"]) _ = Just Info
  severityFor (Namespace _ ["NoLeiosCert"]) _ = Just Info
  severityFor (Namespace _ ["NoEndorserBlock"]) _ = Just Warning
  severityFor (Namespace _ ["EndorserBlockNotApplicable"]) _ = Just Error
  severityFor (Namespace _ ["EndorserBlockCutShort"]) _ = Just Warning
  severityFor (Namespace _ ["Certifying"]) _ = Just Info
  severityFor (Namespace _ ["ForgedEndorserBlock"]) _ = Just Info
  severityFor (Namespace _ ["DidntAdoptBlock"]) _ = Just Error
  severityFor (Namespace _ ["ForgedInvalidBlock"]) _ = Just Error
  severityFor (Namespace _ ["AdoptedBlock"]) _ = Just Info
  severityFor (Namespace _ ["AdoptionThreadDied"]) _ = Just Error
  severityFor _ _ = Nothing

  privacyFor (Namespace _ ["ForgeStateUpdateError"]) _ = Just Confidential
  privacyFor _ _ = Just Public

  metricsDocFor (Namespace _ ["StartLeadershipCheck"]) =
    [("Forge.about-to-lead", "")]
  metricsDocFor (Namespace _ ["SlotIsImmutable"]) =
    [("Forge.slot-is-immutable", "")]
  metricsDocFor (Namespace _ ["BlockFromFuture"]) =
    [("Forge.block-from-future", "")]
  metricsDocFor (Namespace _ ["NoLedgerState"]) =
    [("Forge.could-not-forge", "")]
  metricsDocFor (Namespace _ ["LedgerState"]) = []
  metricsDocFor (Namespace _ ["ForgeStateUpdateError"]) =
    [ ("operationalCertificateStartKESPeriod", "")
    , ("operationalCertificateExpiryKESPeriod", "")
    , ("currentKESPeriod", "")
    , ("remainingKESPeriods", "")
    ]
  metricsDocFor (Namespace _ ["NodeCannotForge"]) =
    [("Forge.could-not-forge", "")]
  metricsDocFor (Namespace _ ["NodeNotLeader"]) =
    [("Forge.node-not-leader", "")]
  metricsDocFor (Namespace _ ["NodeIsLeader"]) =
    [("Forge.node-is-leader", "")]
  metricsDocFor (Namespace _ ["ForgeTickedLedgerState"]) = []
  metricsDocFor (Namespace _ ["ForgingMempoolSnapshot"]) = []
  metricsDocFor (Namespace _ ["ForgedBlock"]) =
    [ ("forgedSlotLast", "Slot number of the last forged block")
    , ("Forge.forged", "Counter of forged blocks")
    ]
  metricsDocFor (Namespace _ ["DidntAdoptBlock"]) =
    [("Forge.didnt-adopt", "")]
  metricsDocFor (Namespace _ ["ForgedInvalidBlock"]) =
    [("Forge.forged-invalid", "")]
  metricsDocFor (Namespace _ ["AdoptedBlock"]) =
    [("Forge.adopted", "")]
  metricsDocFor (Namespace _ ["AdoptionThreadDied"]) =
    [("Forge.adoption-thread-died", "")]
  metricsDocFor _ = []

  documentFor (Namespace _ ["StartLeadershipCheck"]) =
    Just $
      mconcat
        [ "Start of the leadership check. The slot is the slot for which we check"
        , " leadership, which can be ahead of the current slot."
        ]
  documentFor (Namespace _ ["SlotIsImmutable"]) =
    Just $
      mconcat
        [ "Leadership check failed: the tip of the ImmutableDB inhabits the"
        , "  current slot"
        , " "
        , "  This might happen in two cases."
        , " "
        , "   1. the clock moved backwards, on restart we ignored everything from the"
        , "      VolatileDB since it's all in the future, and now the tip of the"
        , "      ImmutableDB points to a block produced in the same slot we're trying"
        , "      to produce a block in"
        , " "
        , "   2. k = 0 and we already adopted a block from another leader of the same"
        , "      slot."
        , " "
        , "  We record both the current slot number as well as the tip of the"
        , "  ImmutableDB."
        , " "
        , " See also <https://github.com/IntersectMBO/ouroboros-consensus/issues/732>"
        ]
  documentFor (Namespace _ ["BlockFromFuture"]) =
    Just $
      mconcat
        [ "Leadership check failed: the current chain contains a block from a slot"
        , "  /after/ the current slot"
        , " "
        , "  This can only happen if the system is under heavy load."
        , " "
        , "  We record both the current slot number as well as the slot number of the"
        , "  block at the tip of the chain."
        , " "
        , "  See also <https://github.com/IntersectMBO/ouroboros-consensus/issues/732>"
        ]
  documentFor (Namespace _ ["NoLedgerState"]) =
    Just $
      mconcat
        [ "Leadership check failed: we were unable to get the ledger state for the"
        , "  point of the block we want to connect to"
        , " "
        , "  This can happen if after choosing which block to connect to the node"
        , "  switched to a different fork. We expect this to happen only rather"
        , "  rarely, so this certainly merits a warning; if it happens a lot, that"
        , "  merits an investigation."
        , " "
        , "  We record both the current slot number as well as the point of the block"
        , "  we attempt to connect the new block to (that we requested the ledger"
        , "  state for)."
        ]
  documentFor (Namespace _ ["LedgerState"]) =
    Just $
      mconcat
        [ "We obtained a ledger state for the point of the block we want to"
        , "  connect to"
        , " "
        , "  We record both the current slot number as well as the point of the block"
        , "  we attempt to connect the new block to (that we requested the ledger"
        , "  state for)."
        ]
  documentFor (Namespace _ ["ForgeStateUpdateError"]) =
    Just $
      mconcat
        [ "Updating the forge state failed."
        , " "
        , "  For example, the KES key could not be evolved anymore."
        , " "
        , "  We record the error returned by 'updateForgeState'."
        ]
  documentFor (Namespace _ ["NodeCannotForge"]) =
    Just $
      mconcat
        [ "We did the leadership check and concluded that we should lead and forge"
        , "  a block, but cannot."
        , " "
        , "  This should only happen rarely and should be logged with warning severity."
        , " "
        , "  Records why we cannot forge a block."
        ]
  documentFor (Namespace _ ["NodeNotLeader"]) =
    Just $
      mconcat
        [ "We did the leadership check and concluded we are not the leader"
        , " "
        , "  We record the current slot number"
        ]
  documentFor (Namespace _ ["NodeIsLeader"]) =
    Just $
      mconcat
        [ "We did the leadership check and concluded we /are/ the leader"
        , "\n"
        , "  The node will soon forge; it is about to read its transactions from the"
        , "  Mempool. This will be followed by ForgedBlock."
        ]
  documentFor (Namespace _ ["ForgeTickedLedgerState"]) =
    Just $
      mconcat
        [ "We ticked the ledger state for the slot of the to-be-forged block. We"
        , " record the slot and the point of the block that the new block extends."
        ]
  documentFor (Namespace _ ["ForgingMempoolSnapshot"]) =
    Just $
      mconcat
        [ "We acquired a mempool snapshot for the to-be-forged block. We record the"
        , " slot, the point of the block that the new block extends, and the point"
        , " the mempool was last synced to."
        ]
  documentFor (Namespace _ ["ForgedBlock"]) =
    Just $
      mconcat
        [ "We forged a block."
        , "\n"
        , "  We record the current slot number, the point of the predecessor, the block"
        , "  itself, the measure of its transactions, and the hash of the endorser"
        , "  block that it certifies, if it contains a Leios certificate"
        , "\n"
        , "  This will be followed by one of three messages:"
        , "\n"
        , "  * AdoptedBlock (normally)"
        , "\n"
        , "  * DidntAdoptBlock (rarely)"
        , "\n"
        , "  * ForgedInvalidBlock (hopefully never, this would indicate a bug)"
        ]
  documentFor (Namespace _ ["StartPreparing"]) =
    Just "We start preparing the block for this slot, on this tip."
  documentFor (Namespace _ ["PreparedTxs"]) =
    Just $
      mconcat
        [ "We selected the transactions of the block for this slot and of the"
        , " endorser block it announces, which ends preparing it."
        ]
  documentFor (Namespace _ ["StartForgePrepared"]) =
    Just "We forge the block prepared for this slot."
  documentFor (Namespace _ ["StartForgeUnprepared"]) =
    Just $
      mconcat
        [ "No block is prepared for this slot on its predecessor, so we forge"
        , " one within the mempool's time bound, which certifies and announces nothing."
        ]
  documentFor (Namespace _ ["NotCertifiable"]) =
    Just $
      mconcat
        [ "The block in this slot cannot certify an endorser block. We record"
        , " the slot number and the reason. The node checks this when it"
        , " prepares a block for a slot it leads."
        ]
  documentFor (Namespace _ ["NoLeiosCert"]) =
    Just $
      mconcat
        [ "The block in this slot can certify the endorser block that the block"
        , " at this point announces. But the node did not aggregate a quorum of"
        , " votes for it before the vote deadline, so it has no certificate and"
        , " the forged block certifies nothing."
        ]
  documentFor (Namespace _ ["NoEndorserBlock"]) =
    Just $
      mconcat
        [ "The node aggregated a certificate of the endorser block at this point,"
        , " but does not hold its closure, so the node could not select a block"
        , " certifying it, and the forged block certifies nothing."
        ]
  documentFor (Namespace _ ["EndorserBlockNotApplicable"]) =
    Just $
      mconcat
        [ "The node aggregated a certificate of the endorser block at this point,"
        , " and holds its closure, but the closure does not apply, so the node"
        , " could not select a block certifying it, and the forged block certifies"
        , " nothing."
        ]
  documentFor (Namespace _ ["EndorserBlockCutShort"]) =
    Just $
      mconcat
        [ "Applying the closure of the endorser block at this point ran into the"
        , " slot, so the block certifies it without transactions."
        ]
  documentFor (Namespace _ ["Certifying"]) =
    Just $
      mconcat
        [ "The closure of the endorser block at this point applied, so the block"
        , " certifies it."
        ]
  documentFor (Namespace _ ["ForgedEndorserBlock"]) =
    Just $
      mconcat
        [ "We forged an endorser block. The ranking block with the hash"
        , "  rankingBlock announces it."
        , "\n"
        , "  We record the current slot number, the hash of the ranking block, the"
        , "  hash of the endorser block, the number of transactions that it"
        , "  references, its size in bytes, and the selected transactions' measure"
        , "  (transaction bytes, execution units, and reference-script bytes)."
        , "  txReferencesSize is the size of the transaction references without the"
        , "  CBOR framing, and size includes the framing. txReferencesSize is zero"
        , "  when the measure has no reference size."
        ]
  documentFor (Namespace _ ["DidntAdoptBlock"]) =
    Just $
      mconcat
        [ "We did not adopt the block we produced, but the block was valid. We"
        , "  must have adopted a block that another leader of the same slot produced"
        , "  before we got the chance of adopting our own block. This is very rare,"
        , "  this warrants a warning."
        ]
  documentFor (Namespace _ ["ForgedInvalidBlock"]) =
    Just $
      mconcat
        [ "We forged a block that is invalid according to the ledger in the"
        , "  ChainDB. This means there is an inconsistency between the mempool"
        , "  validation and the ledger validation. This is a serious error!"
        , "\n"
        , "  Or we forged a block with an invalid header, before announcing or"
        , "  adding it. This is a bug in forging the header."
        ]
  documentFor (Namespace _ ["AdoptedBlock"]) =
    Just $
      mconcat
        [ "We adopted the block we produced, we also trace the transactions"
        , "  that were adopted."
        ]
  documentFor (Namespace _ ["AdoptionThreadDied"]) =
    Just $
      mconcat
        ["Block adoption thread died"]
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["StartLeadershipCheck"]
    , Namespace [] ["SlotIsImmutable"]
    , Namespace [] ["BlockFromFuture"]
    , Namespace [] ["NoLedgerState"]
    , Namespace [] ["LedgerState"]
    , Namespace [] ["ForgeStateUpdateError"]
    , Namespace [] ["NodeCannotForge"]
    , Namespace [] ["NodeNotLeader"]
    , Namespace [] ["NodeIsLeader"]
    , Namespace [] ["ForgeTickedLedgerState"]
    , Namespace [] ["ForgingMempoolSnapshot"]
    , Namespace [] ["ForgedBlock"]
    , Namespace [] ["NotCertifiable"]
    , Namespace [] ["StartPreparing"]
    , Namespace [] ["PreparedTxs"]
    , Namespace [] ["StartForgePrepared"]
    , Namespace [] ["StartForgeUnprepared"]
    , Namespace [] ["NoLeiosCert"]
    , Namespace [] ["NoEndorserBlock"]
    , Namespace [] ["EndorserBlockNotApplicable"]
    , Namespace [] ["EndorserBlockCutShort"]
    , Namespace [] ["Certifying"]
    , Namespace [] ["ForgedEndorserBlock"]
    , Namespace [] ["DidntAdoptBlock"]
    , Namespace [] ["ForgedInvalidBlock"]
    , Namespace [] ["AdoptedBlock"]
    , Namespace [] ["AdoptionThreadDied"]
    ]

--------------------------------------------------------------------------------
-- BlockchainTimeEvent Tracer
--------------------------------------------------------------------------------

instance Show t => LogFormatting (TraceBlockchainTimeEvent t) where
  forMachine _dtal (TraceStartTimeInTheFuture (SystemStart start) toWait) =
    mconcat
      [ "kind" .= String "TStartTimeInTheFuture"
      , "systemStart" .= String (showT start)
      , "toWait" .= String (showT toWait)
      ]
  forMachine _dtal (TraceCurrentSlotUnknown time _) =
    mconcat
      [ "kind" .= String "CurrentSlotUnknown"
      , "time" .= String (showT time)
      ]
  forMachine _dtal (TraceSystemClockMovedBack prevTime newTime) =
    mconcat
      [ "kind" .= String "SystemClockMovedBack"
      , "prevTime" .= String (showT prevTime)
      , "newTime" .= String (showT newTime)
      ]
  forHuman (TraceStartTimeInTheFuture (SystemStart start) toWait) =
    "Waiting "
      <> (Text.pack . show) toWait
      <> " until genesis start time at "
      <> (Text.pack . show) start
  forHuman (TraceCurrentSlotUnknown time _) =
    "Too far from the chain tip to determine the current slot number for the time "
      <> (Text.pack . show) time
  forHuman (TraceSystemClockMovedBack prevTime newTime) =
    "The system wall clock time moved backwards, but within our tolerance "
      <> "threshold. Previous 'current' time: "
      <> (Text.pack . show) prevTime
      <> ". New 'current' time: "
      <> (Text.pack . show) newTime

instance MetaTrace (TraceBlockchainTimeEvent t) where
  namespaceFor TraceStartTimeInTheFuture{} = Namespace [] ["StartTimeInTheFuture"]
  namespaceFor TraceCurrentSlotUnknown{} = Namespace [] ["CurrentSlotUnknown"]
  namespaceFor TraceSystemClockMovedBack{} = Namespace [] ["SystemClockMovedBack"]

  severityFor (Namespace _ ["StartTimeInTheFuture"]) _ = Just Warning
  severityFor (Namespace _ ["CurrentSlotUnknown"]) _ = Just Warning
  severityFor (Namespace _ ["SystemClockMovedBack"]) _ = Just Warning
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["StartTimeInTheFuture"]) =
    Just $
      mconcat
        [ "The start time of the blockchain time is in the future"
        , "\n"
        , " We have to block (for 'NominalDiffTime') until that time comes."
        ]
  documentFor (Namespace _ ["CurrentSlotUnknown"]) =
    Just $
      mconcat
        [ "Current slot is not yet known"
        , "\n"
        , " This happens when the tip of our current chain is so far in the past that"
        , " we cannot translate the current wallclock to a slot number, typically"
        , " during syncing. Until the current slot number is known, we cannot"
        , " produce blocks. Seeing this message during syncing therefore is"
        , " normal and to be expected."
        , "\n"
        , " We record the current time (the time we tried to translate to a 'SlotNo')"
        , " as well as the 'PastHorizonException', which provides detail on the"
        , " bounds between which we /can/ do conversions. The distance between the"
        , " current time and the upper bound should rapidly decrease with consecutive"
        , " 'CurrentSlotUnknown' messages during syncing."
        ]
  documentFor (Namespace _ ["SystemClockMovedBack"]) =
    Just $
      mconcat
        [ "The system clock moved back an acceptable time span, e.g., because of"
        , " an NTP sync."
        , "\n"
        , " The system clock moved back such that the new current slot would be"
        , " smaller than the previous one. If this is within the configured limit, we"
        , " trace this warning but *do not change the current slot*. The current slot"
        , " never decreases, but the current slot may stay the same longer than"
        , " expected."
        , "\n"
        , " When the system clock moved back more than the configured limit, we shut"
        , " down with a fatal exception."
        ]
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["StartTimeInTheFuture"]
    , Namespace [] ["CurrentSlotUnknown"]
    , Namespace [] ["SystemClockMovedBack"]
    ]

--------------------------------------------------------------------------------
-- Gsm Tracer
--------------------------------------------------------------------------------

instance
  ( LogFormatting selection
  , Show selection
  ) =>
  LogFormatting (TraceGsmEvent selection)
  where
  forMachine dtal =
    \case
      GsmEventInitializedInCaughtUp ->
        mconcat
          [ "kind" .= String "GsmEventInitializedInCaughtUp"
          ]
      GsmEventInitializedInPreSyncing ->
        mconcat
          [ "kind" .= String "GsmEventInitializedInPreSyncing"
          ]
      GsmEventEnterCaughtUp i s ->
        mconcat
          [ "kind" .= String "GsmEventEnterCaughtUp"
          , "peerNumber" .= i
          , "currentSelection" .= forMachine dtal s
          ]
      GsmEventLeaveCaughtUp s a ->
        mconcat
          [ "kind" .= String "GsmEventLeaveCaughtUp"
          , "currentSelection" .= forMachine dtal s
          , "age" .= toJSON (show a)
          ]
      GsmEventPreSyncingToSyncing ->
        mconcat
          [ "kind" .= String "GsmEventPreSyncingToSyncing"
          ]
      GsmEventSyncingToPreSyncing ->
        mconcat
          [ "kind" .= String "GsmEventSyncingToPreSyncing"
          ]

  forHuman = showT

  asMetrics =
    \case
      GsmEventEnterCaughtUp{} -> [caughtUp]
      GsmEventLeaveCaughtUp{} -> [preSyncing]
      GsmEventPreSyncingToSyncing{} -> [syncing]
      GsmEventSyncingToPreSyncing{} -> [preSyncing]
      GsmEventInitializedInCaughtUp{} -> [caughtUp]
      GsmEventInitializedInPreSyncing{} -> [preSyncing]
   where
    preSyncing = IntM "GSM.state" 0
    syncing = IntM "GSM.state" 1
    caughtUp = IntM "GSM.state" 2

instance MetaTrace (TraceGsmEvent selection) where
  namespaceFor =
    \case
      GsmEventInitializedInCaughtUp -> Namespace [] ["InitializedInCaughtUp"]
      GsmEventInitializedInPreSyncing -> Namespace [] ["InitializedInPreSyncing"]
      GsmEventEnterCaughtUp{} -> Namespace [] ["EnterCaughtUp"]
      GsmEventLeaveCaughtUp{} -> Namespace [] ["LeaveCaughtUp"]
      GsmEventPreSyncingToSyncing{} -> Namespace [] ["PreSyncingToSyncing"]
      GsmEventSyncingToPreSyncing{} -> Namespace [] ["SyncingToPreSyncing"]

  severityFor ns _ =
    case ns of
      Namespace _ ["InitializedInCaughtUp"] -> Just Notice
      Namespace _ ["InitializedInPreSyncing"] -> Just Notice
      Namespace _ ["EnterCaughtUp"] -> Just Notice
      Namespace _ ["LeaveCaughtUp"] -> Just Warning
      Namespace _ ["PreSyncingToSyncing"] -> Just Notice
      Namespace _ ["SyncingToPreSyncing"] -> Just Notice
      Namespace _ _ -> Nothing

  documentFor = \case
    Namespace _ ["InitializedInCaughtUp"] -> Just "The GSM was initialized in the 'CaughtUp' state"
    Namespace _ ["InitializedInPreSyncing"] -> Just "The GSM was initialized in the 'PreSyncing' state"
    Namespace _ ["EnterCaughtUp"] ->
      Just "Node is caught up"
    Namespace _ ["LeaveCaughtUp"] ->
      Just "Node is not caught up"
    Namespace _ ["PreSyncingToSyncing"] ->
      Just "The Honest Availability Assumption is now satisfied"
    Namespace _ ["SyncingToPreSyncing"] ->
      Just "The Honest Availability Assumption is no longer satisfied"
    Namespace _ _ ->
      Nothing

  metricsDocFor = \case
    Namespace _ ["InitializedInCaughtUp"] -> doc
    Namespace _ ["InitializedInPreSyncing"] -> doc
    Namespace _ ["EnterCaughtUp"] -> doc
    Namespace _ ["LeaveCaughtUp"] -> doc
    Namespace _ ["PreSyncingToSyncing"] -> doc
    Namespace _ ["SyncingToPreSyncing"] -> doc
    Namespace _ _ -> []
   where
    doc =
      [
        ( "GSM.state"
        , "The state of the Genesis State Machine. 0 = PreSyncing, 1 = Syncing, 2 = CaughtUp."
        )
      ]

  allNamespaces =
    [ Namespace [] ["InitializedInCaughtUp"]
    , Namespace [] ["InitializedInPreSyncing"]
    , Namespace [] ["EnterCaughtUp"]
    , Namespace [] ["LeaveCaughtUp"]
    , Namespace [] ["PreSyncingToSyncing"]
    , Namespace [] ["SyncingToPreSyncing"]
    ]

--------------------------------------------------------------------------------
-- CSJ Tracer
--------------------------------------------------------------------------------

instance
  ( LogFormatting peer
  , ConvertRawHash blk
  ) =>
  LogFormatting (Jumping.TraceEventCsj peer blk)
  where
  forMachine dtal = \case
    BecomingObjector prevObjector ->
      mconcat
        [ "kind" .= String "BecomingObjector"
        , "previousObjector" .= (forMachine dtal <$> prevObjector)
        ]
    BlockedOnJump ->
      mconcat
        [ "kind" .= String "BlockedOnJump"
        ]
    InitializedAsDynamo ->
      mconcat
        [ "kind" .= String "InitializedAsDynamo"
        ]
    NoLongerDynamo newDynamo reason ->
      mconcat
        [ "kind" .= String "NoLongerDynamo"
        , "newDynamo" .= (forMachine dtal <$> newDynamo)
        , "reason" .= csjReasonToJSON reason
        ]
    NoLongerObjector newObjector reason ->
      mconcat
        [ "kind" .= String "NoLongerObjector"
        , "newObjector" .= (forMachine dtal <$> newObjector)
        , "reason" .= csjReasonToJSON reason
        ]
    SentJumpInstruction jumpTarget ->
      mconcat
        [ "kind" .= String "SentJumpInstruction"
        , "jumpTarget" .= forMachine dtal jumpTarget
        ]
   where
    csjReasonToJSON = \case
      BecauseCsjDisengage -> String "BecauseCsjDisengage"
      BecauseCsjDisconnect -> String "BecauseCsjDisconnect"

instance MetaTrace (Jumping.TraceEventCsj peer blk) where
  namespaceFor = \case
    BecomingObjector{} -> Namespace [] ["BecomingObjector"]
    BlockedOnJump{} -> Namespace [] ["BlockedOnJump"]
    InitializedAsDynamo{} -> Namespace [] ["InitializedAsDynamo"]
    NoLongerDynamo{} -> Namespace [] ["NoLongerDynamo"]
    NoLongerObjector{} -> Namespace [] ["NoLongerObjector"]
    SentJumpInstruction{} -> Namespace [] ["SentJumpInstruction"]

  severityFor ns _ = case ns of
    Namespace _ ["BecomingObjector"] -> Just Debug
    Namespace _ ["BlockedOnJump"] -> Just Debug
    Namespace _ ["InitializedAsDynamo"] -> Just Debug
    Namespace _ ["NoLongerDynamo"] -> Just Debug
    Namespace _ ["NoLongerObjector"] -> Just Debug
    Namespace _ ["SentJumpInstruction"] -> Just Debug
    Namespace _ _ -> Nothing

  documentFor = \case
    Namespace _ ["BecomingObjector"] -> Just "This peer is becoming the CSJ objector"
    Namespace _ ["BlockedOnJump"] -> Just "This peer is blocked on a CSJ jump"
    Namespace _ ["InitializedAsDynamo"] -> Just "This peer has been initialized as the CSJ dynamo"
    Namespace _ ["NoLongerDynamo"] -> Just "This peer no longer is the CSJ dynamo"
    Namespace _ ["NoLongerObjector"] -> Just "This peer no longer is the CSJ objector"
    Namespace _ ["SentJumpInstruction"] -> Just "This peer has been instructed to jump via CSJ"
    Namespace _ _ -> Nothing

  allNamespaces =
    [ Namespace [] ["BecomingObjector"]
    , Namespace [] ["BlockedOnJump"]
    , Namespace [] ["InitializedAsDynamo"]
    , Namespace [] ["NoLongerDynamo"]
    , Namespace [] ["NoLongerObjector"]
    , Namespace [] ["SentJumpInstruction"]
    ]

--------------------------------------------------------------------------------
-- Devoted BlockFetch Tracer
--------------------------------------------------------------------------------

instance
  ( LogFormatting peer
  , Show peer
  ) =>
  LogFormatting (Jumping.TraceEventDbf peer)
  where
  forMachine dtal =
    \case
      RotatedDynamo oldPeer newPeer ->
        mconcat
          [ "kind" .= String "RotatedDynamo"
          , "oldPeer" .= forMachine dtal oldPeer
          , "newPeer" .= forMachine dtal newPeer
          ]

  forHuman (RotatedDynamo fromPeer toPeer) =
    "Rotated the dynamo from " <> showT fromPeer <> " to " <> showT toPeer

instance MetaTrace (Jumping.TraceEventDbf peer) where
  namespaceFor =
    \case
      RotatedDynamo{} -> Namespace [] ["RotatedDynamo"]

  severityFor ns _ =
    case ns of
      Namespace _ ["RotatedDynamo"] -> Just Info
      Namespace _ _ -> Nothing

  documentFor = \case
    Namespace _ ["RotatedDynamo"] ->
      Just "The ChainSync Jumping module has been asked to rotate its dynamo"
    Namespace _ _ ->
      Nothing

  allNamespaces =
    [ Namespace [] ["RotatedDynamo"]
    ]

--------------------------------------------------------------------------------
-- Chain tip tracer
--------------------------------------------------------------------------------

instance
  ( StandardHash blk
  , ConvertRawHash blk
  ) =>
  LogFormatting (Tip blk)
  where
  forMachine _dtal TipGenesis =
    mconcat ["kind" .= String "TipGenesis"]
  forMachine _dtal (Tip slotNo hash bNo) =
    mconcat
      [ "kind" .= String "Tip"
      , "tipSlotNo" .= toJSON (unSlotNo slotNo)
      , "tipHash" .= renderHeaderHash (Proxy @blk) hash
      , "tipBlockNo" .= toJSON bNo
      ]

  forHuman = showT

{-------------------------------------------------------------------------------
 KES-agent
-------------------------------------------------------------------------------}

--------------------------------------------------------------------------------
-- KES Agent tracer
--------------------------------------------------------------------------------

instance LogFormatting Agent.ServiceClientTrace where
  forMachine _dtal = \case
    Agent.ServiceClientVersionHandshakeTrace _vhdt ->
      mconcat ["kind" .= String "ServiceClientVersionHandshakeTrace"]
    Agent.ServiceClientVersionHandshakeFailed ->
      mconcat ["kind" .= String "ServiceClientVersionHandshakeFailed"]
    Agent.ServiceClientDriverTrace _sdt ->
      mconcat ["kind" .= String "ServiceClientDriverTrace"]
    Agent.ServiceClientSocketClosed ->
      mconcat ["kind" .= String "ServiceClientSocketClosed"]
    Agent.ServiceClientConnected _s ->
      mconcat ["kind" .= String "ServiceClientConnected"]
    Agent.ServiceClientAttemptReconnect{} ->
      mconcat ["kind" .= String "ServiceClientAttemptReconnect"]
    Agent.ServiceClientReceivedKey _tbt ->
      mconcat ["kind" .= String "ServiceClientReceivedKey"]
    Agent.ServiceClientDeclinedKey _tbt ->
      mconcat ["kind" .= String "ServiceClientDeclinedKey"]
    Agent.ServiceClientDroppedKey ->
      mconcat ["kind" .= String "ServiceClientDroppedKey"]
    Agent.ServiceClientOpCertNumberCheck _ _ ->
      mconcat ["kind" .= String "ServiceClientOpCertNumberCheck"]
    Agent.ServiceClientAbnormalTermination _s ->
      mconcat ["kind" .= String "ServiceClientAbnormalTermination"]
    Agent.ServiceClientStopped ->
      mconcat ["kind" .= String "ServiceClientStopped"]

  forHuman = showT

instance MetaTrace Agent.ServiceClientTrace where
  namespaceFor = \case
    Agent.ServiceClientVersionHandshakeTrace _vhdt ->
      Namespace [] ["ServiceClientVersionHandshakeTrace"]
    Agent.ServiceClientVersionHandshakeFailed ->
      Namespace [] ["ServiceClientVersionHandshakeFailed"]
    Agent.ServiceClientDriverTrace _sdt ->
      Namespace [] ["ServiceClientDriverTrace"]
    Agent.ServiceClientSocketClosed ->
      Namespace [] ["ServiceClientSocketClosed"]
    Agent.ServiceClientConnected _s ->
      Namespace [] ["ServiceClientConnected"]
    Agent.ServiceClientAttemptReconnect{} ->
      Namespace [] ["ServiceClientAttemptReconnect"]
    Agent.ServiceClientReceivedKey _tbt ->
      Namespace [] ["ServiceClientReceivedKey"]
    Agent.ServiceClientDeclinedKey _tbt ->
      Namespace [] ["ServiceClientDeclinedKey"]
    Agent.ServiceClientDroppedKey ->
      Namespace [] ["ServiceClientDroppedKey"]
    Agent.ServiceClientOpCertNumberCheck _ _ ->
      Namespace [] ["ServiceClientOpCertNumberCheck"]
    Agent.ServiceClientAbnormalTermination _s ->
      Namespace [] ["ServiceClientAbnormalTermination"]
    Agent.ServiceClientStopped ->
      Namespace [] ["ServiceClientStopped"]

  severityFor ns _ = case ns of
    Namespace [] ["ServiceClientVersionHandshakeTrace"] ->
      Just Debug
    Namespace [] ["ServiceClientVersionHandshakeFailed"] ->
      Just Error
    Namespace [] ["ServiceClientDriverTrace"] ->
      Just Debug
    Namespace [] ["ServiceClientSocketClosed"] ->
      Just Info
    Namespace [] ["ServiceClientConnected"] ->
      Just Info
    Namespace [] ["ServiceClientAttemptReconnect"] ->
      Just Info
    Namespace [] ["ServiceClientReceivedKey"] ->
      Just Info
    Namespace [] ["ServiceClientDeclinedKey"] ->
      Just Info
    Namespace [] ["ServiceClientDroppedKey"] ->
      Just Info
    Namespace [] ["ServiceClientOpCertNumberCheck"] ->
      Just Debug
    Namespace [] ["ServiceClientAbnormalTermination"] ->
      Just Error
    Namespace [] ["ServiceClientStopped"] ->
      Just Info
    Namespace _ _ -> Nothing

  documentFor _ = Nothing
  allNamespaces =
    [ Namespace [] ["ServiceClientVersionHandshakeTrace"]
    , Namespace [] ["ServiceClientVersionHandshakeFailed"]
    , Namespace [] ["ServiceClientDriverTrace"]
    , Namespace [] ["ServiceClientSocketClosed"]
    , Namespace [] ["ServiceClientConnected"]
    , Namespace [] ["ServiceClientAttemptReconnect"]
    , Namespace [] ["ServiceClientReceivedKey"]
    , Namespace [] ["ServiceClientDeclinedKey"]
    , Namespace [] ["ServiceClientDroppedKey"]
    , Namespace [] ["ServiceClientOpCertNumberCheck"]
    , Namespace [] ["ServiceClientAbnormalTermination"]
    , Namespace [] ["ServiceClientStopped"]
    ]

instance LogFormatting KESAgentClientTrace where
  forMachine dtal = \case
    KESAgentClientException ex ->
      mconcat
        [ "kind" .= String "KESAgentClientException"
        , "exception" .= String (Text.pack $ show ex)
        ]
    KESAgentClientTrace t ->
      mconcat
        [ "kind" .= String "KESAgentClientTrace"
        , "trace" .= forMachine dtal t
        ]

  forHuman = showT

instance MetaTrace KESAgentClientTrace where
  namespaceFor = \case
    KESAgentClientException _ ->
      Namespace [] ["KESAgentClientException"]
    KESAgentClientTrace t -> nsCast $ namespaceFor t

  severityFor (Namespace [] ["KESAgentClientException"]) _ = Just Error
  severityFor ns (Just (KESAgentClientTrace t)) = severityFor (nsCast ns) (Just t)
  severityFor ns Nothing =
    severityFor (nsCast ns :: Namespace Agent.ServiceClientTrace) Nothing
  severityFor _ _ = Nothing

  documentFor _ = Nothing

  allNamespaces =
    Namespace [] ["KESAgentClientException"]
      : fmap nsCast (allNamespaces :: [Namespace Agent.ServiceClientTrace])

--------------------------------------------------------------------------------
-- Peras
--------------------------------------------------------------------------------

-- TODO: Move this to a proper place. A lot of this is duplicated in the
--       ToObject instance. This is likely in an incorrect place. Fix
--       duplication.

-- | Object diffusion is instantiated once per diffused object kind: Peras
-- certificates and Peras votes. EKG metric names don't carry the tracer
-- namespace, so each kind supplies its own prefix; sharing one would make
-- cert and vote metrics overwrite each other.
--
-- The two kinds share the same 'TraceObjectDiffusionInbound' \/
-- 'TraceObjectDiffusionOutbound' type and are told apart by their object-id
-- type, which is what the instances below match on. The object type itself is
-- a type family ('PerasCert' \/ 'PerasVote') and so cannot appear in an
-- instance head; it is left free. A further diffusion kind adds its own pair
-- of instances for its own object-id type.
perasCertMetricsPrefix, perasVoteMetricsPrefix :: Text.Text
perasCertMetricsPrefix = "perasCert"
perasVoteMetricsPrefix = "perasVote"

forMachineObjectDiffusionInbound ::
  TraceObjectDiffusionInbound objectId object ->
  Aeson.Object
forMachineObjectDiffusionInbound = \case
  TraceObjectDiffusionInboundCollectedObjects payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionInboundCollectedObjects"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionInboundAddedObjects payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionInboundAddedObjects"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionInboundRecvControlMessage payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionInboundRecvControlMessage"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionInboundCanRequestMoreObjects payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionInboundCanRequestMoreObjects"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionInboundCannotRequestMoreObjects payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionInboundCannotRequestMoreObjects"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionInboundAwaitReply ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionInboundAwaitReply"
      ]
  TraceObjectDiffusionInboundServerIdle ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionInboundServerIdle"
      ]

asMetricsObjectDiffusionInbound ::
  Text.Text ->
  TraceObjectDiffusionInbound objectId object ->
  [Metric]
asMetricsObjectDiffusionInbound prefix = \case
  TraceObjectDiffusionInboundCollectedObjects collected ->
    [IntM (prefix <> "ObjectsCollected") (fromIntegral collected)]
  TraceObjectDiffusionInboundAddedObjects (NumObjectsProcessed added) ->
    [CounterM (prefix <> "ObjectsAdded") (Just (fromIntegral added))]
  _ -> []

metricsDocForObjectDiffusionInbound ::
  Text.Text ->
  Namespace a ->
  [(Text.Text, Text.Text)]
metricsDocForObjectDiffusionInbound prefix = \case
  Namespace _ ["TraceObjectDiffusionInboundCollectedObjects"] ->
    [
      ( prefix <> "ObjectsCollected"
      , "number of objects about to be inserted into the pool"
      )
    ]
  Namespace _ ["TraceObjectDiffusionInboundAddedObjects"] ->
    [
      ( prefix <> "ObjectsAdded"
      , "total number of objects accepted into the pool"
      )
    ]
  _ -> []

namespaceForObjectDiffusionInbound ::
  TraceObjectDiffusionInbound objectId object ->
  Namespace a
namespaceForObjectDiffusionInbound = \case
  TraceObjectDiffusionInboundCollectedObjects _ ->
    Namespace [] ["TraceObjectDiffusionInboundCollectedObjects"]
  TraceObjectDiffusionInboundAddedObjects _ ->
    Namespace [] ["TraceObjectDiffusionInboundAddedObjects"]
  TraceObjectDiffusionInboundRecvControlMessage _ ->
    Namespace [] ["TraceObjectDiffusionInboundRecvControlMessage"]
  TraceObjectDiffusionInboundCanRequestMoreObjects _ ->
    Namespace [] ["TraceObjectDiffusionInboundCanRequestMoreObjects"]
  TraceObjectDiffusionInboundCannotRequestMoreObjects _ ->
    Namespace [] ["TraceObjectDiffusionInboundCannotRequestMoreObjects"]
  TraceObjectDiffusionInboundAwaitReply ->
    Namespace [] ["TraceObjectDiffusionInboundAwaitReply"]
  TraceObjectDiffusionInboundServerIdle ->
    Namespace [] ["TraceObjectDiffusionInboundServerIdle"]

documentForObjectDiffusionInbound :: Namespace a -> Maybe Text.Text
documentForObjectDiffusionInbound = \case
  Namespace _ ["TraceObjectDiffusionInboundCollectedObjects"] ->
    Just
      "The number of objects received from the peer that are about to be inserted\
      \ into the object pool."
  Namespace _ ["TraceObjectDiffusionInboundAddedObjects"] ->
    Just
      "The pass/fail breakdown of the objects just handed to the object pool."
  Namespace _ ["TraceObjectDiffusionInboundRecvControlMessage"] ->
    Just
      "A control message was received from the outbound peer governor, and is\
      \ about to be acted on."
  Namespace _ ["TraceObjectDiffusionInboundCanRequestMoreObjects"] ->
    Just
      "There is room to request more objects from the peer; the payload is how\
      \ many."
  Namespace _ ["TraceObjectDiffusionInboundCannotRequestMoreObjects"] ->
    Just
      "No more objects can be requested from the peer for now; the payload is how\
      \ many are already in flight."
  Namespace _ ["TraceObjectDiffusionInboundAwaitReply"] ->
    Just
      "The server has no object IDs immediately available after its current cursor and will wait.\
      \ All previously advertised objects have been processed before this caught-up event can be emitted."
  Namespace _ ["TraceObjectDiffusionInboundServerIdle"] ->
    Just
      "The server's bounded wait expired without new object IDs, returning agency to the client."
  _ -> Nothing

severityForObjectDiffusionInbound :: Namespace a -> Maybe SeverityS
severityForObjectDiffusionInbound = \case
  Namespace _ ["TraceObjectDiffusionInboundCollectedObjects"] -> Just Info
  Namespace _ ["TraceObjectDiffusionInboundAddedObjects"] -> Just Info
  Namespace _ ["TraceObjectDiffusionInboundRecvControlMessage"] -> Just Info
  Namespace _ ["TraceObjectDiffusionInboundCanRequestMoreObjects"] -> Just Info
  Namespace _ ["TraceObjectDiffusionInboundCannotRequestMoreObjects"] -> Just Info
  Namespace _ ["TraceObjectDiffusionInboundAwaitReply"] -> Just Info
  Namespace _ ["TraceObjectDiffusionInboundServerIdle"] -> Just Info
  _ -> Nothing

allNamespacesObjectDiffusionInbound :: [Namespace a]
allNamespacesObjectDiffusionInbound =
  [ Namespace [] ["TraceObjectDiffusionInboundCollectedObjects"]
  , Namespace [] ["TraceObjectDiffusionInboundAddedObjects"]
  , Namespace [] ["TraceObjectDiffusionInboundRecvControlMessage"]
  , Namespace [] ["TraceObjectDiffusionInboundCanRequestMoreObjects"]
  , Namespace [] ["TraceObjectDiffusionInboundCannotRequestMoreObjects"]
  , Namespace [] ["TraceObjectDiffusionInboundAwaitReply"]
  , Namespace [] ["TraceObjectDiffusionInboundServerIdle"]
  ]

-- | Peras certificate diffusion, inbound side.
instance LogFormatting (TraceObjectDiffusionInbound PerasRoundNo object) where
  forMachine _ = forMachineObjectDiffusionInbound
  asMetrics = asMetricsObjectDiffusionInbound perasCertMetricsPrefix

instance MetaTrace (TraceObjectDiffusionInbound PerasRoundNo object) where
  namespaceFor = namespaceForObjectDiffusionInbound
  severityFor ns _ = severityForObjectDiffusionInbound ns
  documentFor = documentForObjectDiffusionInbound
  metricsDocFor = metricsDocForObjectDiffusionInbound perasCertMetricsPrefix
  allNamespaces = allNamespacesObjectDiffusionInbound

-- | Peras vote diffusion, inbound side.
instance LogFormatting (TraceObjectDiffusionInbound PerasVoteId object) where
  forMachine _ = forMachineObjectDiffusionInbound
  asMetrics = asMetricsObjectDiffusionInbound perasVoteMetricsPrefix

instance MetaTrace (TraceObjectDiffusionInbound PerasVoteId object) where
  namespaceFor = namespaceForObjectDiffusionInbound
  severityFor ns _ = severityForObjectDiffusionInbound ns
  documentFor = documentForObjectDiffusionInbound
  metricsDocFor = metricsDocForObjectDiffusionInbound perasVoteMetricsPrefix
  allNamespaces = allNamespacesObjectDiffusionInbound

forMachineObjectDiffusionOutbound ::
  ( Show objectId
  , Show object
  ) =>
  TraceObjectDiffusionOutbound objectId object ->
  Aeson.Object
forMachineObjectDiffusionOutbound = \case
  TraceObjectDiffusionOutboundRecvMsgRequestObjectIds payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionOutboundRecvMsgRequestObjectIds"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionOutboundSendMsgReplyObjectIds payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionOutboundSendMsgReplyObjectIds"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionOutboundSendMsgAwaitReply ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionOutboundSendMsgAwaitReply"
      ]
  TraceObjectDiffusionOutboundSendMsgServerIdle ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionOutboundSendMsgServerIdle"
      ]
  TraceObjectDiffusionOutboundRecvMsgRequestObjects payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionOutboundRecvMsgRequestObjects"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionOutboundSendMsgReplyObjects payload ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionOutboundSendMsgReplyObjects"
      , "payload" .= String (Text.pack . show $ payload)
      ]
  TraceObjectDiffusionOutboundTerminated ->
    mconcat
      [ "kind" .= String "TraceObjectDiffusionOutboundTerminated"
      ]

asMetricsObjectDiffusionOutbound ::
  Text.Text ->
  TraceObjectDiffusionOutbound objectId object ->
  [Metric]
asMetricsObjectDiffusionOutbound prefix = \case
  TraceObjectDiffusionOutboundSendMsgReplyObjects objects ->
    [CounterM (prefix <> "ObjectsSent") (Just (length objects))]
  _ -> []

metricsDocForObjectDiffusionOutbound ::
  Text.Text ->
  Namespace a ->
  [(Text.Text, Text.Text)]
metricsDocForObjectDiffusionOutbound prefix = \case
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgReplyObjects"] ->
    [
      ( prefix <> "ObjectsSent"
      , "total number of objects served to peers"
      )
    ]
  _ -> []

namespaceForObjectDiffusionOutbound ::
  TraceObjectDiffusionOutbound objectId object ->
  Namespace a
namespaceForObjectDiffusionOutbound = \case
  TraceObjectDiffusionOutboundRecvMsgRequestObjectIds _ ->
    Namespace [] ["TraceObjectDiffusionOutboundRecvMsgRequestObjectIds"]
  TraceObjectDiffusionOutboundSendMsgReplyObjectIds _ ->
    Namespace [] ["TraceObjectDiffusionOutboundSendMsgReplyObjectIds"]
  TraceObjectDiffusionOutboundSendMsgAwaitReply ->
    Namespace [] ["TraceObjectDiffusionOutboundSendMsgAwaitReply"]
  TraceObjectDiffusionOutboundSendMsgServerIdle ->
    Namespace [] ["TraceObjectDiffusionOutboundSendMsgServerIdle"]
  TraceObjectDiffusionOutboundRecvMsgRequestObjects _ ->
    Namespace [] ["TraceObjectDiffusionOutboundRecvMsgRequestObjects"]
  TraceObjectDiffusionOutboundSendMsgReplyObjects _ ->
    Namespace [] ["TraceObjectDiffusionOutboundSendMsgReplyObjects"]
  TraceObjectDiffusionOutboundTerminated ->
    Namespace [] ["TraceObjectDiffusionOutboundTerminated"]

documentForObjectDiffusionOutbound :: Namespace a -> Maybe Text.Text
documentForObjectDiffusionOutbound = \case
  Namespace _ ["TraceObjectDiffusionOutboundRecvMsgRequestObjectIds"] ->
    Just
      "The peer asked for object ids; the payload is how many it asked for."
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgReplyObjectIds"] ->
    Just
      "The object ids about to be sent to the peer in reply."
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgAwaitReply"] ->
    Just
      "No IDs are immediately available, so the server will wait."
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgServerIdle"] ->
    Just
      "No IDs became available before the bounded blocking wait expired."
  Namespace _ ["TraceObjectDiffusionOutboundRecvMsgRequestObjects"] ->
    Just
      "The peer asked for the objects with these ids."
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgReplyObjects"] ->
    Just
      "The objects about to be sent to the peer in reply."
  Namespace _ ["TraceObjectDiffusionOutboundTerminated"] ->
    Just
      "The peer sent MsgDone, ending the object diffusion session."
  _ -> Nothing

severityForObjectDiffusionOutbound :: Namespace a -> Maybe SeverityS
severityForObjectDiffusionOutbound = \case
  Namespace _ ["TraceObjectDiffusionOutboundRecvMsgRequestObjectIds"] -> Just Info
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgReplyObjectIds"] -> Just Info
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgAwaitReply"] -> Just Info
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgServerIdle"] -> Just Info
  Namespace _ ["TraceObjectDiffusionOutboundRecvMsgRequestObjects"] -> Just Info
  Namespace _ ["TraceObjectDiffusionOutboundSendMsgReplyObjects"] -> Just Info
  Namespace _ ["TraceObjectDiffusionOutboundTerminated"] -> Just Info
  _ -> Nothing

allNamespacesObjectDiffusionOutbound :: [Namespace a]
allNamespacesObjectDiffusionOutbound =
  [ Namespace [] ["TraceObjectDiffusionOutboundRecvMsgRequestObjectIds"]
  , Namespace [] ["TraceObjectDiffusionOutboundSendMsgReplyObjectIds"]
  , Namespace [] ["TraceObjectDiffusionOutboundSendMsgAwaitReply"]
  , Namespace [] ["TraceObjectDiffusionOutboundSendMsgServerIdle"]
  , Namespace [] ["TraceObjectDiffusionOutboundRecvMsgRequestObjects"]
  , Namespace [] ["TraceObjectDiffusionOutboundSendMsgReplyObjects"]
  , Namespace [] ["TraceObjectDiffusionOutboundTerminated"]
  ]

-- | Peras certificate diffusion, outbound side.
instance
  Show object =>
  LogFormatting (TraceObjectDiffusionOutbound PerasRoundNo object)
  where
  forMachine _ = forMachineObjectDiffusionOutbound
  asMetrics = asMetricsObjectDiffusionOutbound perasCertMetricsPrefix

instance MetaTrace (TraceObjectDiffusionOutbound PerasRoundNo object) where
  namespaceFor = namespaceForObjectDiffusionOutbound
  severityFor ns _ = severityForObjectDiffusionOutbound ns
  documentFor = documentForObjectDiffusionOutbound
  metricsDocFor = metricsDocForObjectDiffusionOutbound perasCertMetricsPrefix
  allNamespaces = allNamespacesObjectDiffusionOutbound

-- | Peras vote diffusion, outbound side.
instance
  Show object =>
  LogFormatting (TraceObjectDiffusionOutbound PerasVoteId object)
  where
  forMachine _ = forMachineObjectDiffusionOutbound
  asMetrics = asMetricsObjectDiffusionOutbound perasVoteMetricsPrefix

instance MetaTrace (TraceObjectDiffusionOutbound PerasVoteId object) where
  namespaceFor = namespaceForObjectDiffusionOutbound
  severityFor ns _ = severityForObjectDiffusionOutbound ns
  documentFor = documentForObjectDiffusionOutbound
  metricsDocFor = metricsDocForObjectDiffusionOutbound perasVoteMetricsPrefix
  allNamespaces = allNamespacesObjectDiffusionOutbound

--------------------------------------------------------------------------------
-- Peras cert inclusion Tracer
--------------------------------------------------------------------------------

instance
  Show (PerasCert blk) =>
  LogFormatting (TracePerasCertInclusionEvent blk)
  where
  forMachine _dtal = \case
    TracePerasCertInclusionNoCertToInclude slotNo ->
      mconcat
        [ "kind" .= String "TracePerasCertInclusionNoCertToInclude"
        , "slot" .= unSlotNo slotNo
        ]
    TracePerasCertInclusionRulesDecision slotNo roundNo decision ->
      mconcat
        [ "kind" .= String "TracePerasCertInclusionRulesDecision"
        , "slot" .= unSlotNo slotNo
        , "round" .= unPerasRoundNo roundNo
        , "decision" .= String (showT decision)
        ]
    TracePerasCertInclusionPerasNotEnabledInEraAtSlot slotNo ->
      mconcat
        [ "kind" .= String "TracePerasCertInclusionPerasNotEnabledInEraAtSlot"
        , "slot" .= unSlotNo slotNo
        ]
    TracePerasCertInclusionPerasNotEnabledByNode ->
      mconcat
        [ "kind" .= String "TracePerasCertInclusionPerasNotEnabledByNode"
        ]
    TracePerasCertInclusionPastHorizonException slotNo err ->
      mconcat
        [ "kind" .= String "TracePerasCertInclusionPastHorizonException"
        , "slot" .= unSlotNo slotNo
        , "error" .= String (showT err)
        ]
    TracePerasCertInclusionError slotNo err ->
      mconcat
        [ "kind" .= String "TracePerasCertInclusionError"
        , "slot" .= unSlotNo slotNo
        , "error" .= String (showT err)
        ]

  forHuman = \case
    TracePerasCertInclusionNoCertToInclude slotNo ->
      "No Peras certificate available to include in slot "
        <> showT (unSlotNo slotNo)
    TracePerasCertInclusionRulesDecision slotNo roundNo decision ->
      "Peras certificate inclusion rules decided "
        <> showT decision
        <> " in slot "
        <> showT (unSlotNo slotNo)
        <> ", round "
        <> showT (unPerasRoundNo roundNo)
    TracePerasCertInclusionPerasNotEnabledInEraAtSlot slotNo ->
      "Peras is not enabled for the era containing slot "
        <> showT (unSlotNo slotNo)
    TracePerasCertInclusionPerasNotEnabledByNode ->
      "Peras is not enabled by the node."
    TracePerasCertInclusionPastHorizonException slotNo err ->
      "Encountered a past horizon exception while determining the Peras round for slot "
        <> showT (unSlotNo slotNo)
        <> ": "
        <> showT err
    TracePerasCertInclusionError slotNo err ->
      "Error evaluating Peras certificate inclusion rules for slot "
        <> showT (unSlotNo slotNo)
        <> ": "
        <> showT err

  asMetrics (TracePerasCertInclusionRulesDecision _slotNo _roundNo decision) =
    case decision of
      Peras.IncludeCert{} ->
        [CounterM "perasIncludeCertDecision" (Just 1)]
      Peras.DoNotIncludeCert{} ->
        [CounterM "perasDoNotIncludeCertDecision" (Just 1)]
  asMetrics _ = []

instance MetaTrace (TracePerasCertInclusionEvent blk) where
  namespaceFor TracePerasCertInclusionNoCertToInclude{} =
    Namespace [] ["NoCertToInclude"]
  namespaceFor TracePerasCertInclusionRulesDecision{} =
    Namespace [] ["RulesDecision"]
  namespaceFor TracePerasCertInclusionPerasNotEnabledInEraAtSlot{} =
    Namespace [] ["NotEnabledInEraAtSlot"]
  namespaceFor TracePerasCertInclusionPerasNotEnabledByNode =
    Namespace [] ["NotEnabledByNode"]
  namespaceFor TracePerasCertInclusionPastHorizonException{} =
    Namespace [] ["PastHorizonException"]
  namespaceFor TracePerasCertInclusionError{} =
    Namespace [] ["Error"]

  severityFor (Namespace _ ["NoCertToInclude"]) _ = Just Debug
  severityFor (Namespace _ ["RulesDecision"]) _ = Just Info
  severityFor (Namespace _ ["NotEnabledInEraAtSlot"]) _ = Just Debug
  severityFor (Namespace _ ["NotEnabledByNode"]) _ = Just Info
  severityFor (Namespace _ ["PastHorizonException"]) _ = Just Warning
  severityFor (Namespace _ ["Error"]) _ = Just Error
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["NoCertToInclude"]) =
    Just
      "There is no Peras certificate available to include in the block being forged."
  documentFor (Namespace _ ["RulesDecision"]) =
    Just
      "The decision taken by the Peras certificate inclusion rules, i.e. whether a\
      \ certificate is to be included in the block being forged, and why."
  documentFor (Namespace _ ["NotEnabledInEraAtSlot"]) =
    Just "Peras is not enabled for the era containing the current slot."
  documentFor (Namespace _ ["NotEnabledByNode"]) =
    Just "Peras is not enabled by the current node."
  documentFor (Namespace _ ["PastHorizonException"]) =
    Just "A past horizon exception occurred while determining the current Peras round."
  documentFor (Namespace _ ["Error"]) =
    Just "An error occurred while evaluating Peras certificate inclusion rules."
  documentFor _ = Nothing

  metricsDocFor (Namespace _ ["RulesDecision"]) =
    [
      ( "perasIncludeCertDecision"
      , "number of occurences when Peras included certificate in block"
      )
    ,
      ( "perasDoNotIncludeCertDecision"
      , "number of occurences when Peras decided not to include certificate in block"
      )
    ]
  metricsDocFor _ = []

  allNamespaces =
    [ Namespace [] ["NoCertToInclude"]
    , Namespace [] ["RulesDecision"]
    , Namespace [] ["NotEnabledInEraAtSlot"]
    , Namespace [] ["NotEnabledByNode"]
    , Namespace [] ["PastHorizonException"]
    , Namespace [] ["Error"]
    ]

--------------------------------------------------------------------------------
-- Peras vote forging Tracer
--------------------------------------------------------------------------------

instance
  ( StandardHash blk
  , Show (PerasVote blk)
  , Show (PerasCert blk)
  , Show (PerasError blk)
  ) =>
  LogFormatting (TracePerasVoteForgingEvent blk)
  where
  forMachine _dtal = \case
    TracePerasVotingNoForgingCredentials roundNo ->
      mconcat
        [ "kind" .= String "TracePerasVotingNoForgingCredentials"
        , "round" .= unPerasRoundNo roundNo
        ]
    TracePerasVotingNoVoteAfterFirstSlotInRound roundNo slotInRound ->
      mconcat
        [ "kind" .= String "TracePerasVotingNoVoteAfterFirstSlotInRound"
        , "round" .= unPerasRoundNo roundNo
        , "slotInRound" .= slotInRound
        ]
    TracePerasVotingNotAVoterInRound roundNo poolId ->
      mconcat
        [ "kind" .= String "TracePerasVotingNotAVoterInRound"
        , "round" .= unPerasRoundNo roundNo
        , "poolId" .= String (showT poolId)
        ]
    TracePerasVotingRulesDecision roundNo decision ->
      mconcat
        [ "kind" .= String "TracePerasVotingRulesDecision"
        , "round" .= unPerasRoundNo roundNo
        , "decision" .= String (showT decision)
        ]
    TracePerasVotingForgeError roundNo poolId err ->
      mconcat
        [ "kind" .= String "TracePerasVotingForgeError"
        , "round" .= unPerasRoundNo roundNo
        , "poolId" .= String (showT poolId)
        , "error" .= String (showT err)
        ]
    TracePerasVotingForgedVote roundNo poolId vote ->
      mconcat
        [ "kind" .= String "TracePerasVotingForgedVote"
        , "round" .= unPerasRoundNo roundNo
        , "poolId" .= String (showT poolId)
        , "vote" .= String (showT vote)
        ]
    TracePerasVotingAddVoteResult roundNo result ->
      mconcat
        [ "kind" .= String "TracePerasVotingAddVoteResult"
        , "round" .= unPerasRoundNo roundNo
        , "result" .= String (showT result)
        ]
    TracePerasVotingAddCertChainSelOutcome roundNo outcome ->
      mconcat
        [ "kind" .= String "TracePerasVotingAddCertChainSelOutcome"
        , "round" .= unPerasRoundNo roundNo
        , "outcome" .= String (showT outcome)
        ]
    TracePerasVotingCantReadEnv err ->
      mconcat
        [ "kind" .= String "TracePerasVotingCantReadEnv"
        , "error" .= String (Text.pack err)
        ]
    TracePerasVotingViewError roundNo err ->
      mconcat
        [ "kind" .= String "TracePerasVotingViewError"
        , "round" .= unPerasRoundNo roundNo
        , "error" .= String (showT err)
        ]
    TracePerasVotingPerasNotEnabledInEraAtSlot currentSlot ->
      mconcat
        [ "kind" .= String "TracePerasVotingPerasNotEnabledInEraAtSlot"
        , "slot" .= currentSlot
        ]
    TracePerasVotingPerasNotEnabledByNode ->
      mconcat
        [ "kind" .= String "TracePerasVotingPerasNotEnabledByNode"
        ]

  forHuman = \case
    TracePerasVotingNoForgingCredentials roundNo ->
      "Not voting in Peras round "
        <> showT (unPerasRoundNo roundNo)
        <> ": vote forging credentials are not currently installed in the node"
    TracePerasVotingNoVoteAfterFirstSlotInRound roundNo slotInRound ->
      "Not voting in Peras round "
        <> showT (unPerasRoundNo roundNo)
        <> ": past the first slot of the round (slot "
        <> showT slotInRound
        <> ")"
    TracePerasVotingNotAVoterInRound roundNo poolId ->
      "Credential for pool "
        <> showT poolId
        <> " is not eligible to vote in Peras round "
        <> showT (unPerasRoundNo roundNo)
    TracePerasVotingRulesDecision roundNo decision ->
      "Peras voting rules decided "
        <> showT decision
        <> " in round "
        <> showT (unPerasRoundNo roundNo)
    TracePerasVotingForgeError roundNo poolId err ->
      "Forging vote for pool "
        <> showT poolId
        <> " in Peras round "
        <> showT (unPerasRoundNo roundNo)
        <> " failed: "
        <> showT err
    TracePerasVotingForgedVote roundNo poolId vote ->
      "Pool "
        <> showT poolId
        <> " forged Peras vote in round "
        <> showT (unPerasRoundNo roundNo)
        <> ": "
        <> showT vote
    TracePerasVotingAddVoteResult roundNo result ->
      "Adding the Peras vote of round "
        <> showT (unPerasRoundNo roundNo)
        <> " to the vote DB: "
        <> showT result
    TracePerasVotingAddCertChainSelOutcome roundNo outcome ->
      "Adding the Peras certificate of round "
        <> showT (unPerasRoundNo roundNo)
        <> " to the cert DB: "
        <> showT outcome
    TracePerasVotingCantReadEnv err ->
      "Could not read the Peras voting environment: " <> Text.pack err
    TracePerasVotingViewError roundNo err ->
      "Could not obtain the Peras voting view for round "
        <> showT (unPerasRoundNo roundNo)
        <> ": "
        <> showT err
    TracePerasVotingPerasNotEnabledInEraAtSlot currentSlot ->
      "Peras is not enabled in the era at slot " <> showT currentSlot
    TracePerasVotingPerasNotEnabledByNode ->
      "Peras is not enabled by this node"

  asMetrics (TracePerasVotingRulesDecision _ decision) =
    case decision of
      Peras.Vote{} ->
        [CounterM "perasVotedForBlock" (Just 1)]
      Peras.NoVote{} ->
        [CounterM "perasNotVotedForBlock" (Just 1)]
  asMetrics (TracePerasVotingForgedVote _ _ _) =
    [CounterM "perasForgedVote" (Just 1)]
  asMetrics _ = []

instance MetaTrace (TracePerasVoteForgingEvent blk) where
  namespaceFor TracePerasVotingNoForgingCredentials{} =
    Namespace [] ["NoForgingCredentials"]
  namespaceFor TracePerasVotingNoVoteAfterFirstSlotInRound{} =
    Namespace [] ["NoVoteAfterFirstSlotInRound"]
  namespaceFor TracePerasVotingNotAVoterInRound{} =
    Namespace [] ["NotAVoterInRound"]
  namespaceFor TracePerasVotingRulesDecision{} =
    Namespace [] ["RulesDecision"]
  namespaceFor TracePerasVotingForgeError{} =
    Namespace [] ["ForgeError"]
  namespaceFor TracePerasVotingForgedVote{} =
    Namespace [] ["ForgedVote"]
  namespaceFor TracePerasVotingAddVoteResult{} =
    Namespace [] ["AddVoteResult"]
  namespaceFor TracePerasVotingAddCertChainSelOutcome{} =
    Namespace [] ["AddCertChainSelOutcome"]
  namespaceFor TracePerasVotingCantReadEnv{} =
    Namespace [] ["CantReadEnv"]
  namespaceFor TracePerasVotingViewError{} =
    Namespace [] ["ViewError"]
  namespaceFor TracePerasVotingPerasNotEnabledInEraAtSlot{} =
    Namespace [] ["PerasNotEnabledInEraAtSlot"]
  namespaceFor TracePerasVotingPerasNotEnabledByNode{} =
    Namespace [] ["PerasNotEnabledByNode"]

  severityFor (Namespace _ ["NoForgingCredentials"]) _ = Just Info
  severityFor (Namespace _ ["NoVoteAfterFirstSlotInRound"]) _ = Just Debug
  severityFor (Namespace _ ["NotAVoterInRound"]) _ = Just Debug
  severityFor (Namespace _ ["RulesDecision"]) _ = Just Info
  severityFor (Namespace _ ["ForgeError"]) _ = Just Warning
  severityFor (Namespace _ ["ForgedVote"]) _ = Just Info
  severityFor (Namespace _ ["AddVoteResult"]) _ = Just Info
  severityFor (Namespace _ ["AddCertChainSelOutcome"]) _ = Just Info
  severityFor (Namespace _ ["CantReadEnv"]) _ = Just Error
  severityFor (Namespace _ ["ViewError"]) _ = Just Error
  severityFor (Namespace _ ["PerasNotEnabledInEraAtSlot"]) _ = Just Info
  severityFor (Namespace _ ["PerasNotEnabledByNode"]) _ = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["NoForgingCredentials"]) =
    Just
      "This node has no credentials to forge a Peras vote in the current round."
  documentFor (Namespace _ ["NoVoteAfterFirstSlotInRound"]) =
    Just
      "Votes are only cast in the first slot of a Peras round, and this slot is not it."
  documentFor (Namespace _ ["NotAVoterInRound"]) =
    Just
      "This node was not elected to the voting committee of the current Peras round."
  documentFor (Namespace _ ["RulesDecision"]) =
    Just
      "The decision taken by the Peras voting rules, i.e. whether a vote is to be\
      \ cast in the current round, and why."
  documentFor (Namespace _ ["ForgeError"]) =
    Just
      "An error occurred while forging a Peras vote for the current round."
  documentFor (Namespace _ ["ForgedVote"]) =
    Just
      "A Peras vote was forged for the current round."
  documentFor (Namespace _ ["AddVoteResult"]) =
    Just
      "The result of adding the freshly forged vote to the Peras vote DB, which is\
      \ where it may complete a quorum and yield a new certificate."
  documentFor (Namespace _ ["AddCertChainSelOutcome"]) =
    Just
      "The outcome of handing a certificate generated by the freshly forged vote to\
      \ chain selection."
  documentFor (Namespace _ ["CantReadEnv"]) =
    Just
      "The Peras voting environment could not be read."
  documentFor (Namespace _ ["ViewError"]) =
    Just "The Peras voting view could not be obtained for the current round."
  documentFor (Namespace _ ["PerasNotEnabledInEraAtSlot"]) =
    Just "Peras is not enabled in the era at the current slot."
  documentFor (Namespace _ ["PerasNotEnabledByNode"]) =
    Just "Peras is not enabled by this node."
  documentFor _ = Nothing

  metricsDocFor (Namespace _ ["RulesDecision"]) =
    [
      ( "perasVotedForBlock"
      , "number of peras decisions to vote for a block"
      )
    ,
      ( "perasNotVotedForBlock"
      , "numbers of peras decisions not to vote for a block"
      )
    ]
  metricsDocFor _ = []

  allNamespaces =
    [ Namespace [] ["NoForgingCredentials"]
    , Namespace [] ["NoVoteAfterFirstSlotInRound"]
    , Namespace [] ["NotAVoterInRound"]
    , Namespace [] ["RulesDecision"]
    , Namespace [] ["ForgeError"]
    , Namespace [] ["ForgedVote"]
    , Namespace [] ["AddVoteResult"]
    , Namespace [] ["AddCertChainSelOutcome"]
    , Namespace [] ["CantReadEnv"]
    , Namespace [] ["ViewError"]
    , Namespace [] ["PerasNotEnabledInEraAtSlot"]
    , Namespace [] ["PerasNotEnabledByNode"]
    ]

--------------------------------------------------------------------------------
-- Testnet Tracer
--------------------------------------------------------------------------------

instance LogFormatting TestnetTrace where
  forMachine _ (AdvertLog numCerts numVotes chainLen boost slotNo blockHashStr blockNum) =
    mconcat
      [ "kind" .= String "AdvertLog"
      , "numCerts" .= numCerts
      , "numVotes" .= numVotes
      , "chainLength" .= chainLen
      , "perasBoost" .= boost
      , "slotNo" .= slotNo
      , "headerHash" .= blockHashStr
      , "blockNo" .= blockNum
      ]

instance MetaTrace TestnetTrace where
  namespaceFor AdvertLog{} =
    Namespace [] ["AdvertLog"]

  severityFor (Namespace _ ["AdvertLog"]) _ = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["AdvertLog"]) =
    Just
      "Advertise to the testnet."
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["AdvertLog"]
    ]
