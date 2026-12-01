{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | How the node's Leios voter's events are logged.
module Ouroboros.Consensus.Tracing.LeiosVoting () where

import Cardano.Crypto.Hash (hashToStringAsHex)
import Cardano.Crypto.Leios (LeiosSeatId (..))
import Cardano.Logging
import Data.Aeson (Value (String), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Text as Text
import Ouroboros.Consensus.Block (SlotNo (..))
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint (..)
  , LeiosVote (..)
  , RankingBlockHash (..)
  , prettyLeiosPoint
  )
import Ouroboros.Consensus.Leios.Voting
  ( TraceLeiosVoting (..)
  , ValidationSummary (..)
  )

instance LogFormatting TraceLeiosVoting where
  forMachine _dtal = \case
    TraceLeiosEbValidated point summary ->
      mconcat
        [ "kind" .= String "EbValidated"
        , pointFields point
        , "reapplied" .= summaryReapplied summary
        , "validated" .= summaryValidated summary
        ]
    TraceLeiosEbTxApplied point ->
      mconcat ["kind" .= String "EbTxApplied", pointFields point]
    TraceLeiosVoted vote ->
      mconcat
        [ "kind" .= String "Voted"
        , "rbHash" .= String (Text.pack (hashToStringAsHex (unRankingBlockHash (voteAnnouncingRbHash vote))))
        , "seat" .= leiosSeatIndex (voteSeatId vote)
        ]
    TraceLeiosNotVoted point reason ->
      mconcat ["kind" .= String "NotVoted", pointFields point, "reason" .= showT reason]

  forHuman = \case
    TraceLeiosEbValidated point summary ->
      "Validated endorser block "
        <> pretty point
        <> ": reapplied "
        <> showT (summaryReapplied summary)
        <> " transactions, validated "
        <> showT (summaryValidated summary)
        <> " in full"
    TraceLeiosEbTxApplied point ->
      "Applied a transaction of endorser block " <> pretty point
    TraceLeiosVoted vote ->
      "Voted in seat " <> showT (leiosSeatIndex (voteSeatId vote))
    TraceLeiosNotVoted point reason ->
      "Did not vote for endorser block " <> pretty point <> ": " <> showT reason
   where
    pretty = Text.pack . prettyLeiosPoint

instance MetaTrace TraceLeiosVoting where
  namespaceFor = \case
    TraceLeiosEbValidated{} -> Namespace [] ["EbValidated"]
    TraceLeiosEbTxApplied{} -> Namespace [] ["EbTxApplied"]
    TraceLeiosVoted{} -> Namespace [] ["Voted"]
    TraceLeiosNotVoted{} -> Namespace [] ["NotVoted"]

  severityFor (Namespace _ ["EbValidated"]) _ = Just Info
  -- One per transaction of each endorser block the node validates.
  severityFor (Namespace _ ["EbTxApplied"]) _ = Just Debug
  severityFor (Namespace _ ["Voted"]) _ = Just Info
  severityFor (Namespace _ ["NotVoted"]) _ = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["EbValidated"]) =
    Just
      "The node applied all transactions of an endorser block its tip announces, and may vote for it: how many it reapplied, as validated before, and how many it validated in full."
  documentFor (Namespace _ ["EbTxApplied"]) =
    Just
      "The node applied the next transaction of the endorser block it validates."
  documentFor (Namespace _ ["Voted"]) =
    Just "The node voted in a seat for the endorser block of an announcement."
  documentFor (Namespace _ ["NotVoted"]) =
    Just "The node will not vote for an endorser block, and why."
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["EbValidated"]
    , Namespace [] ["EbTxApplied"]
    , Namespace [] ["Voted"]
    , Namespace [] ["NotVoted"]
    ]

pointFields :: LeiosPoint -> Aeson.Object
pointFields (MkLeiosPoint (SlotNo slot) ebHash) =
  mconcat ["slot" .= slot, "ebHash" .= String (Text.pack (hashToStringAsHex ebHash))]
