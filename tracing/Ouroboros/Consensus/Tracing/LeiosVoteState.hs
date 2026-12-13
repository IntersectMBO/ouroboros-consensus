{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | How the events of the node's Leios vote state are logged.
module Ouroboros.Consensus.Tracing.LeiosVoteState () where

import Cardano.Crypto.Hash (hashToStringAsHex)
import Cardano.Crypto.Leios (LeiosSeatId (..))
import Cardano.Logging
import Data.Aeson (Object, Value (String), (.=))
import qualified Data.Text as Text
import Ouroboros.Consensus.Block (SlotNo (..))
import Ouroboros.Consensus.Leios.Types (LeiosVote (..), RankingBlockHash (..))
import Ouroboros.Consensus.Leios.VoteState (TraceLeiosVoteState (..))

instance LogFormatting TraceLeiosVoteState where
  forMachine _dtal = \case
    TraceLeiosVoteAdding vote ->
      mconcat ["kind" .= String "VoteAdding", voteFields vote]
    TraceLeiosVoteAwaitingWindow vote early ->
      mconcat ["kind" .= String "VoteAwaitingWindow", voteFields vote, "early" .= early]
    TraceLeiosVoteValidated vote ->
      mconcat ["kind" .= String "VoteValidated", voteFields vote]
    TraceLeiosCertified (SlotNo slot) rbHash _cert ->
      mconcat ["kind" .= String "Certified", "slot" .= slot, "rbHash" .= rbHashText rbHash]
    TraceLeiosAggregationFailed rbHash err ->
      mconcat
        ["kind" .= String "AggregationFailed", "rbHash" .= rbHashText rbHash, "error" .= showT err]
    TraceLeiosQuorumMissed rbHash weight ->
      mconcat
        [ "kind" .= String "QuorumMissed"
        , "rbHash" .= rbHashText rbHash
        , "weight" .= (fromRational weight :: Double)
        ]

  forHuman = \case
    TraceLeiosVoteAdding vote -> "Adding " <> prettyVote vote
    TraceLeiosVoteAwaitingWindow vote early ->
      "Waiting " <> showT early <> " for the window of " <> prettyVote vote
    TraceLeiosVoteValidated vote -> "Validated " <> prettyVote vote
    TraceLeiosCertified (SlotNo slot) rbHash _cert ->
      "Certified the announcement of "
        <> rbHashText rbHash
        <> " in election slot "
        <> showT slot
    TraceLeiosAggregationFailed rbHash err ->
      "Could not aggregate the votes for the announcement of "
        <> rbHashText rbHash
        <> ": "
        <> showT err
    TraceLeiosQuorumMissed rbHash weight ->
      "The announcement of "
        <> rbHashText rbHash
        <> " missed its quorum with weight "
        <> showT (fromRational weight :: Double)

instance MetaTrace TraceLeiosVoteState where
  namespaceFor = \case
    TraceLeiosVoteAdding{} -> Namespace [] ["VoteAdding"]
    TraceLeiosVoteAwaitingWindow{} -> Namespace [] ["VoteAwaitingWindow"]
    TraceLeiosVoteValidated{} -> Namespace [] ["VoteValidated"]
    TraceLeiosCertified{} -> Namespace [] ["Certified"]
    TraceLeiosAggregationFailed{} -> Namespace [] ["AggregationFailed"]
    TraceLeiosQuorumMissed{} -> Namespace [] ["QuorumMissed"]

  -- One of each of the first three per vote the node receives.
  severityFor (Namespace _ ["VoteAdding"]) _ = Just Debug
  severityFor (Namespace _ ["VoteAwaitingWindow"]) _ = Just Debug
  severityFor (Namespace _ ["VoteValidated"]) _ = Just Debug
  severityFor (Namespace _ ["Certified"]) _ = Just Info
  severityFor (Namespace _ ["AggregationFailed"]) _ = Just Warning
  severityFor (Namespace _ ["QuorumMissed"]) _ = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["VoteAdding"]) =
    Just "The node starts to add a vote, and to check whether it should."
  documentFor (Namespace _ ["VoteAwaitingWindow"]) =
    Just
      "A vote arrived before its window opened, so the node waits this long, in seconds, before adding it."
  documentFor (Namespace _ ["VoteValidated"]) =
    Just "The node validated a vote, its seat and signature, and has yet to add it."
  documentFor (Namespace _ ["Certified"]) =
    Just
      "The votes for an announcement reached quorum, and the node aggregated them into its certificate."
  documentFor (Namespace _ ["AggregationFailed"]) =
    Just "The node could not aggregate the votes for an announcement, though they reached quorum."
  documentFor (Namespace _ ["QuorumMissed"]) =
    Just
      "The deadline of the votes for an announcement passed with only this much weight voting for it, short of quorum. Many of these, for announcements of valid endorser blocks, mean the diffusion period is too short for the network."
  documentFor _ = Nothing

  allNamespaces =
    [ Namespace [] ["VoteAdding"]
    , Namespace [] ["VoteAwaitingWindow"]
    , Namespace [] ["VoteValidated"]
    , Namespace [] ["Certified"]
    , Namespace [] ["AggregationFailed"]
    , Namespace [] ["QuorumMissed"]
    ]

voteFields :: LeiosVote -> Object
voteFields MkLeiosVote{voteAnnouncingRbHash, voteSeatId} =
  mconcat ["rbHash" .= rbHashText voteAnnouncingRbHash, "seat" .= leiosSeatIndex voteSeatId]

prettyVote :: LeiosVote -> Text.Text
prettyVote MkLeiosVote{voteAnnouncingRbHash, voteSeatId} =
  "the vote of seat "
    <> showT (leiosSeatIndex voteSeatId)
    <> " for the announcement of "
    <> rbHashText voteAnnouncingRbHash

rbHashText :: RankingBlockHash -> Text.Text
rbHashText = Text.pack . hashToStringAsHex . unRankingBlockHash
