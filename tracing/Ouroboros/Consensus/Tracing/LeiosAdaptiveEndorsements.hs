{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | How the node's adaptive endorsements are logged.
module Ouroboros.Consensus.Tracing.LeiosAdaptiveEndorsements () where

import Cardano.Crypto.Hash (hashToStringAsHex)
import Cardano.Logging
import Data.Aeson (Value (String), (.=))
import qualified Data.Text as Text
import Ouroboros.Consensus.Block (SlotNo (..))
import Ouroboros.Consensus.Leios.AdaptiveEndorsements (TraceLeiosAdaptiveEb (..))
import Ouroboros.Consensus.Leios.Types (LeiosPoint (..), prettyLeiosPoint)

instance LogFormatting TraceLeiosAdaptiveEb where
  forMachine
    _dtal
    TraceLeiosAdaptiveEb
      { aebPoint = MkLeiosPoint (SlotNo slot) ebHash
      , aebCertifiable
      , aebQuorumReached
      , aebCapacityScale
      } =
      mconcat
        [ "kind" .= String "Sample"
        , "slot" .= slot
        , "ebHash" .= String (Text.pack (hashToStringAsHex ebHash))
        , "certifiable" .= aebCertifiable
        , "quorumReached" .= aebQuorumReached
        , "capacityScale" .= aebCapacityScale
        ]

  forHuman TraceLeiosAdaptiveEb{aebPoint, aebCertifiable, aebQuorumReached, aebCapacityScale} =
    "Endorser block "
      <> Text.pack (prettyLeiosPoint aebPoint)
      <> (if aebCertifiable then " was certifiable" else " was not certifiable")
      <> (if aebQuorumReached then " and reached its quorum" else " and missed its quorum")
      <> "; the node forges with "
      <> showT aebCapacityScale
      <> " of the endorser-block capacity"

  asMetrics TraceLeiosAdaptiveEb{aebCapacityScale} =
    [DoubleM "leiosAdaptiveEbCapacityScale" aebCapacityScale]

instance MetaTrace TraceLeiosAdaptiveEb where
  namespaceFor TraceLeiosAdaptiveEb{} = Namespace [] ["Sample"]

  severityFor (Namespace _ ["Sample"]) _ = Just Info
  severityFor _ _ = Nothing

  documentFor (Namespace _ ["Sample"]) =
    Just
      "One sample of adaptive endorsements, at the block after one that announced: whether the announced endorser block was certifiable and reached its quorum, and the share of the protocol's endorser-block capacity the node forges with now."
  documentFor _ = Nothing

  metricsDocFor (Namespace _ ["Sample"]) =
    [
      ( "leiosAdaptiveEbCapacityScale"
      , "The share of the protocol's endorser-block capacity the node forges with."
      )
    ]
  metricsDocFor _ = []

  allNamespaces = [Namespace [] ["Sample"]]
