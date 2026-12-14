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
import Ouroboros.Consensus.Leios.VoteState (AddVoteResult (..), TraceLeiosVoteState (..))

instance LogFormatting TraceLeiosVoteState where
  forMachine _dtal = \case
    TraceLeiosVoteAdding vote ->
      mconcat ["kind" .= String "VoteAdding", voteFields vote]
    TraceLeiosVoteAwaitingWindow vote early ->
      mconcat ["kind" .= String "VoteAwaitingWindow", voteFields vote, "early" .= early]
    TraceLeiosVoteValidated vote ->
      mconcat ["kind" .= String "VoteValidated", voteFields vote]
    TraceLeiosVoteResult vote result -> case result of
      Added weight tally ->
        mconcat
          [ "kind" .= String "VoteAdded"
          , voteFields vote
          , "weight" .= (fromRational weight :: Double)
          , "tally" .= (fromRational tally :: Double)
          ]
      ArrivedTooLate -> mconcat ["kind" .= String "VoteArrivedTooLate", voteFields vote]
      AlreadyKnown -> mconcat ["kind" .= String "VoteAlreadyKnown", voteFields vote]
      NotAnnounced -> mconcat ["kind" .= String "VoteNotAnnounced", voteFields vote]
      VoteInvalid reason ->
        mconcat ["kind" .= String "VoteInvalid", voteFields vote, "reason" .= showT reason]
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
    TraceLeiosVoteResult vote result -> case result of
      Added _weight tally ->
        "Added "
          <> prettyVote vote
          <> ", which brings its tally to "
          <> showT (fromRational tally :: Double)
      ArrivedTooLate -> "Dropped " <> prettyVote vote <> ", which arrived after its deadline"
      AlreadyKnown -> "Dropped " <> prettyVote vote <> ", which the node already has"
      NotAnnounced ->
        "Dropped " <> prettyVote vote <> ", for an announcement the node does not relay"
      VoteInvalid reason -> "Dropped " <> prettyVote vote <> ", which is invalid: " <> showT reason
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
    TraceLeiosVoteResult _vote result -> case result of
      Added{} -> Namespace [] ["VoteAdded"]
      ArrivedTooLate -> Namespace [] ["VoteArrivedTooLate"]
      AlreadyKnown -> Namespace [] ["VoteAlreadyKnown"]
      NotAnnounced -> Namespace [] ["VoteNotAnnounced"]
      VoteInvalid{} -> Namespace [] ["VoteInvalid"]
    TraceLeiosCertified{} -> Namespace [] ["Certified"]
    TraceLeiosAggregationFailed{} -> Namespace [] ["AggregationFailed"]
    TraceLeiosQuorumMissed{} -> Namespace [] ["QuorumMissed"]

  -- Per vote the node receives.
  severityFor (Namespace _ ["VoteAdding"]) _ = Just Debug
  severityFor (Namespace _ ["VoteAwaitingWindow"]) _ = Just Debug
  severityFor (Namespace _ ["VoteValidated"]) _ = Just Debug
  severityFor (Namespace _ ["VoteAdded"]) _ = Just Debug
  severityFor (Namespace _ ["VoteAlreadyKnown"]) _ = Just Debug
  severityFor (Namespace _ ["VoteNotAnnounced"]) _ = Just Debug
  severityFor (Namespace _ ["VoteInvalid"]) _ = Just Debug
  severityFor (Namespace _ ["VoteArrivedTooLate"]) _ = Just Info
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
  documentFor (Namespace _ ["VoteAdded"]) =
    Just
      "The node added a vote, which it keeps and relays: with the weight of its seat, and the tally, the weight now voting for its announcement."
  documentFor (Namespace _ ["VoteArrivedTooLate"]) =
    Just
      "The node had a vote only after its deadline, or after it forgot its election, so it neither keeps nor relays it. Many of these mean the diffusion period is too short for the network, or that the node verifies votes too slowly."
  documentFor (Namespace _ ["VoteAlreadyKnown"]) =
    Just "The node already had a vote of the seat in its election."
  documentFor (Namespace _ ["VoteNotAnnounced"]) =
    Just "The node does not relay the announcement a vote is for."
  documentFor (Namespace _ ["VoteInvalid"]) =
    Just
      "The seat of a vote has no key in the committee, or its signature does not verify under it. A peer that sent it is disconnected."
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
    , Namespace [] ["VoteAdded"]
    , Namespace [] ["VoteArrivedTooLate"]
    , Namespace [] ["VoteAlreadyKnown"]
    , Namespace [] ["VoteNotAnnounced"]
    , Namespace [] ["VoteInvalid"]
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
