{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | How the node's Leios voter's events are logged.
module Ouroboros.Consensus.Tracing.LeiosVoting () where

import Cardano.Crypto.Hash (hashToStringAsHex)
import Cardano.Crypto.Leios (LeiosSeatId (..))
import Cardano.Logging
import Data.Aeson (Value (String), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Text as Text
import Ouroboros.Consensus.Block (SlotNo (..), ValidationInfo (..), ValidationSummary (..))
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint (..)
  , LeiosVote (..)
  , RankingBlockHash (..)
  , prettyLeiosPoint
  )
import Ouroboros.Consensus.Leios.Voting (TraceLeiosVoting (..))

instance LogFormatting TraceLeiosVoting where
  forMachine _dtal = \case
    TraceLeiosEbValidating point ->
      mconcat ["kind" .= String "EbValidating", pointFields point]
    TraceLeiosEbValidated point summary duration ->
      mconcat
        [ "kind" .= String "EbValidated"
        , pointFields point
        , "reapplied" .= summaryReapplied summary
        , "validated" .= IntMap.size (summaryApplied summary)
        , "duration" .= duration
        ]
    TraceLeiosEbTxValidated point info ->
      mconcat
        [ "kind" .= String "EbTxValidated"
        , pointFields point
        , case info of
            Applied txHash -> "applied" .= String (Text.pack (hashToStringAsHex txHash))
            Reapplied txHash -> "reapplied" .= String (Text.pack (hashToStringAsHex txHash))
        ]
    TraceLeiosVoted
      point
      MkLeiosVote{voteAnnouncingRbHash = MkRankingBlockHash rbHash, voteSeatId} ->
        mconcat
          [ "kind" .= String "Voted"
          , pointFields point
          , "rbHash" .= String (Text.pack (hashToStringAsHex rbHash))
          , "seat" .= leiosSeatIndex voteSeatId
          ]
    TraceLeiosNotVoted point reason ->
      mconcat ["kind" .= String "NotVoted", pointFields point, "reason" .= showT reason]

  forHuman = \case
    TraceLeiosEbValidating point -> "Validating endorser block " <> pretty point
    TraceLeiosEbValidated point summary duration ->
      "Validated endorser block "
        <> pretty point
        <> ": reapplied "
        <> showT (summaryReapplied summary)
        <> " transactions, validated "
        <> showT (IntMap.size (summaryApplied summary))
        <> " in full, in "
        <> showT (realToFrac duration * 1000 :: Double)
        <> " ms"
    TraceLeiosEbTxValidated point info ->
      ( case info of
          Applied txHash -> "Applied transaction " <> Text.pack (hashToStringAsHex txHash)
          Reapplied txHash -> "Reapplied transaction " <> Text.pack (hashToStringAsHex txHash)
      )
        <> " of endorser block "
        <> pretty point
    TraceLeiosVoted point vote ->
      "Voted for endorser block "
        <> pretty point
        <> " in seat "
        <> showT (leiosSeatIndex (voteSeatId vote))
    TraceLeiosNotVoted point reason ->
      "Did not vote for endorser block " <> pretty point <> ": " <> showT reason
   where
    pretty = Text.pack . prettyLeiosPoint

instance MetaTrace TraceLeiosVoting where
  namespaceFor = \case
    TraceLeiosEbValidating{} -> Namespace [] ["EbValidating"]
    TraceLeiosEbValidated{} -> Namespace [] ["EbValidated"]
    TraceLeiosEbTxValidated{} -> Namespace [] ["EbTxValidated"]
    TraceLeiosVoted{} -> Namespace [] ["Voted"]
    TraceLeiosNotVoted{} -> Namespace [] ["NotVoted"]

  severityFor (Namespace _ ["EbValidating"]) _ = Just Info
  severityFor (Namespace _ ["EbValidated"]) _ = Just Info
  -- One per transaction of each endorser block the node validates.
  severityFor (Namespace _ ["EbTxValidated"]) _ = Just Debug
  severityFor (Namespace _ ["Voted"]) _ = Just Info
  severityFor (Namespace _ ["NotVoted"]) _ = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["EbValidating"]) =
    Just "The node started validating the endorser block of its current vote round."
  documentFor (Namespace _ ["EbValidated"]) =
    Just
      "The node applied all transactions of an endorser block its tip announces, and may vote for it: how many it reapplied, as validated before, how many it validated in full, and how long that took in seconds."
  documentFor (Namespace _ ["EbTxValidated"]) =
    Just
      "A transaction of the endorser block the node validates validated, in full or reapplied."
  documentFor (Namespace _ ["Voted"]) =
    Just "The node voted in a seat for the endorser block of an announcement."
  documentFor (Namespace _ ["NotVoted"]) =
    Just "The node will not vote for an endorser block, and why."
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["EbValidating"]
    , Namespace [] ["EbValidated"]
    , Namespace [] ["EbTxValidated"]
    , Namespace [] ["Voted"]
    , Namespace [] ["NotVoted"]
    ]

pointFields :: LeiosPoint -> Aeson.Object
pointFields (MkLeiosPoint (SlotNo slot) ebHash) =
  mconcat ["slot" .= slot, "ebHash" .= String (Text.pack (hashToStringAsHex ebHash))]
