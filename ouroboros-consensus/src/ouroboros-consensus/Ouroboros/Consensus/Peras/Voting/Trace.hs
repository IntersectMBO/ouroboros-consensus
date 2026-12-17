{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

module Ouroboros.Consensus.Peras.Voting.Trace
  ( TracePerasVoteForgingEvent (..)
  ) where

import Data.Word (Word64)
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks)
import Ouroboros.Consensus.Block
  ( BlockSupportsPeras (..)
  , PerasCert
  , PerasRoundNo
  , PerasVote
  , SlotNo
  , StandardHash
  , ValidatedPerasVote
  )
import Ouroboros.Consensus.Committee.Types (PoolId)
import Ouroboros.Consensus.Peras.Voting.Rules (PerasVotingRulesDecision)
import Ouroboros.Consensus.Storage.ChainDB
  ( AddPerasCertChainSelOutcome
  , AddPerasVoteResult
  , PerasVotingViewError
  )

-- | Peras vote forging events.
data TracePerasVoteForgingEvent blk
  = -- | We currently have no Peras voting credentials in the node's active
    -- block-forging candidates.
    --
    -- This is not a fatal error, but means that we will not forge any votes
    -- until the node operator provides the appropriate credentials and sends
    -- a SIGHUP signal to reload block-forging candidates.
    TracePerasVotingNoForgingCredentials
      -- | The current round number
      PerasRoundNo
  | -- | We do nothing unless we are on the first slot of a round
    TracePerasVotingNoVoteAfterFirstSlotInRound
      -- | The current round number
      PerasRoundNo
      -- | The current slot number within the round
      Word64
  | -- | This credential is not eligible to vote in the current round
    TracePerasVotingNotAVoterInRound
      -- | The current round number
      PerasRoundNo
      -- | The pool associated with this credential
      PoolId
  | -- | The decision made by the voting rules for a given round
    TracePerasVotingRulesDecision
      -- | The current round number
      PerasRoundNo
      -- | The reason to forge or not forge a vote
      (PerasVotingRulesDecision blk)
  | -- | We tried to forge a vote but something went wrong
    TracePerasVotingForgeError
      -- | The current round number
      PerasRoundNo
      -- | The pool associated with this credential
      PoolId
      -- | The vote forging error
      (PerasError blk)
  | -- | We forged a vote for the current round
    TracePerasVotingForgedVote
      -- | The current round number
      PerasRoundNo
      -- | The pool associated with this credential
      PoolId
      -- | The forged vote
      (ValidatedPerasVote blk)
  | -- | The result of adding the vote to the PerasVoteDB
    TracePerasVotingAddVoteResult
      -- | The current round number
      PerasRoundNo
      -- | The result of adding the vote to the chain
      (AddPerasVoteResult blk)
  | -- | The result of adding the certificate to the PerasCertDB
    TracePerasVotingAddCertChainSelOutcome
      -- | The current round number
      PerasRoundNo
      -- | The result of adding the certificate to the chain
      AddPerasCertChainSelOutcome
  | -- | An error occurred while trying to evaluate the voting rules
    TracePerasVotingViewError
      -- | The current round number
      PerasRoundNo
      -- | The error that occurred while trying to evaluate the voting rules
      PerasVotingViewError
  | -- | TODO: get rid of this when we no longer read stuff from env variables
    TracePerasVotingCantReadEnv String
  | -- | Peras is not enabled for the era containing the current slot
    TracePerasVotingPerasNotEnabledInEraAtSlot
      -- | The current slot number
      SlotNo
  | -- The Peras is disabled through "PerasEnabled = false" configuration flag
    TracePerasVotingPerasNotEnabledByNode

deriving instance
  ( StandardHash blk
  , Show (PerasVote blk)
  , Show (PerasCert blk)
  , Show (PerasError blk)
  ) =>
  Show (TracePerasVoteForgingEvent blk)
deriving instance
  ( StandardHash blk
  , Eq (PerasVote blk)
  , Eq (PerasCert blk)
  , Eq (PerasError blk)
  ) =>
  Eq (TracePerasVoteForgingEvent blk)
deriving instance
  ( StandardHash blk
  , NoThunks (PerasVote blk)
  , NoThunks (PerasCert blk)
  , NoThunks (PerasError blk)
  ) =>
  NoThunks (TracePerasVoteForgingEvent blk)
deriving instance
  Generic (TracePerasVoteForgingEvent blk)
