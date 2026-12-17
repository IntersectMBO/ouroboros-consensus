{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Ouroboros.Consensus.Peras.Context
  ( -- * Bounded Peras epoch context
    BoundedPerasEpochContext (..)
  , withinEpochContext

    -- * Peras epoch context resolver and handle
  , PerasEpochContextResolver (..)
  , PerasEpochContextNotFoundForRound (..)
  , resolveRoundNo
  , perasEpochContextResolverBounds
  , PerasEpochContextResolverHandle (..)
  , mockPerasEpochContextResolverHandle
  , withResolvedRoundNo
  , verifyPerasVoteWithHandle
  , verifyPerasCertWithHandle
  , forgePerasVoteIfEligibleWithHandle

    -- * Extracting and resolving Peras epoch contexts from the node state
  , StateSupportsPerasEpochContext (..)
  , initPerasEpochContextResolverFromUntickedState
  , tickPerasEpochContextResolver
  , preparePerasEpochContextForNextEpoch
  , preparePerasEpochContextForNextEpochIfWithinStabWin

    -- * Time resolution
  , TimeResolutionContext (..)
  , runQueryWithContext
  , runQueryEraIndexedWithContext
  , TimeResolutionContextHandle (..)
  , runQueryWithContextHandle

    -- * Next-epoch detection
  , EpochCrossing (..)
  , DetectNextEpochError
  , isNextEpoch
  )
where

import Cardano.Binary
  ( FromCBOR (..)
  , ToCBOR (..)
  , decodeListLen
  , decodeListLenOf
  , encodeListLen
  )
import Cardano.Ledger.Slot (Duration (Duration), (+*))
import Cardano.Prelude (maybeToEither)
import Control.Exception (Exception)
import Control.Monad.Class.MonadSTM (STM)
import Data.Bifunctor (Bifunctor (..))
import qualified Data.ByteString.Char8 as ByteString
import Data.Data (Proxy (..))
import Data.Kind (Type)
import Data.Maybe.Strict (StrictMaybe (..), fromSMaybe, strictMaybeToMaybe)
import Data.SOP (K (..))
import Data.SOP.Strict (NS (..))
import Data.Typeable (Typeable)
import Data.Word (Word64, Word8)
import GHC.Generics (Generic)
import Ouroboros.Consensus.Block.Abstract
  ( BlockProtocol
  , EpochNo (..)
  , Point
  , SlotNo
  , WithOrigin (..)
  )
import Ouroboros.Consensus.Block.SupportsPeras
  ( BlockSupportsPeras (..)
  , IsPerasCert (..)
  , IsPerasError (..)
  , IsPerasVote (..)
  , PerasCert
  , PerasEpochContext (..)
  , PerasRoundNo
  , PerasVote
  , PerasVotingCommittee
  , ValidatedPerasCert
  , ValidatedPerasVote
  )
import Ouroboros.Consensus.Committee.Crypto (PrivateKey)
import Ouroboros.Consensus.Committee.Types (PoolId)
import Ouroboros.Consensus.Config (TopLevelConfig, configConsensus, configLedger)
import Ouroboros.Consensus.HardFork.Abstract (HasHardForkHistory (..))
import Ouroboros.Consensus.HardFork.History.Qry
  ( EpochToPerasRoundInfo (..)
  , EraIndexed (..)
  , PastHorizonException
  , Qry
  , epochToPerasRoundInfo
  , epochToSlot'
  , forgetEraIndex
  , runQuery
  , runQueryEraIndexed
  , slotToEpoch'
  )
import Ouroboros.Consensus.HeaderValidation
  ( HeaderState
  , Ticked
  , annTipSlotNo
  , headerStateTip
  )
import Ouroboros.Consensus.Ledger.Abstract (EmptyMK, LedgerConfig, LedgerState)
import Ouroboros.Consensus.Peras.Params
  ( PerasEnabled
  , PerasParams
  , perasEnabledToMaybe
  , pattern NoPerasEnabled
  , pattern PerasEnabled
  )
import Ouroboros.Consensus.Protocol.Abstract (ConsensusConfig)
import Ouroboros.Consensus.Storage.Serialisation
  ( DecodeDisk (..)
  , EncodeDisk (..)
  )
import Ouroboros.Consensus.Util.CBOR (decodeStrictMaybe, encodeStrictMaybe)
import Ouroboros.Consensus.Util.IOLike
  ( IOLike
  , MonadSTM
  , MonadThrow
  , NoThunks (..)
  , newTVarIO
  , readTVar
  , throwSTM
  )

-- * Bounded Peras epoch context

-- | A 'PerasEpochContext' that is valid only in a given range of round numbers
data BoundedPerasEpochContext blk
  = BoundedPerasEpochContext
  { startPerasRoundNo :: !PerasRoundNo
  -- ^ Inclusive lower bound
  , endPerasRoundNo :: !PerasRoundNo
  -- ^ Exclusive upper bound
  , epochContext :: !(PerasEpochContext blk)
  -- ^ Epcoh context that is valid within the given bounds
  }

deriving instance
  Show (PerasEpochContext blk) =>
  Show (BoundedPerasEpochContext blk)
deriving instance
  Eq (PerasEpochContext blk) =>
  Eq (BoundedPerasEpochContext blk)
deriving instance
  NoThunks (PerasEpochContext blk) =>
  NoThunks (BoundedPerasEpochContext blk)
deriving instance
  Generic (BoundedPerasEpochContext blk)

instance
  ( Typeable blk
  , FromCBOR (PerasVotingCommittee blk)
  ) =>
  FromCBOR (BoundedPerasEpochContext blk)
  where
  fromCBOR = do
    decodeListLenOf 3
    startPerasRoundNo <- fromCBOR
    endPerasRoundNo <- fromCBOR
    epochContext <- fromCBOR
    pure
      BoundedPerasEpochContext
        { startPerasRoundNo
        , endPerasRoundNo
        , epochContext
        }

instance
  ( Typeable blk
  , ToCBOR (PerasVotingCommittee blk)
  ) =>
  ToCBOR (BoundedPerasEpochContext blk)
  where
  toCBOR
    BoundedPerasEpochContext
      { startPerasRoundNo
      , endPerasRoundNo
      , epochContext
      } =
      encodeListLen 3
        <> toCBOR startPerasRoundNo
        <> toCBOR endPerasRoundNo
        <> toCBOR epochContext

instance
  FromCBOR (BoundedPerasEpochContext blk) =>
  DecodeDisk blk (BoundedPerasEpochContext blk)
  where
  decodeDisk _ccfg = fromCBOR

instance
  ToCBOR (BoundedPerasEpochContext blk) =>
  EncodeDisk blk (BoundedPerasEpochContext blk)
  where
  encodeDisk _ccfg = toCBOR

-- | Check whether a given 'PerasRoundNo' is within the bounds of a
-- 'BoundedPerasEpochContext'.
--
-- Returns the corresponding 'PerasEpochContext' if the round number is within
-- the bounds, or 'Nothing' otherwise.
withinEpochContext ::
  PerasRoundNo ->
  BoundedPerasEpochContext blk ->
  Maybe (PerasEpochContext blk)
withinEpochContext roundNo boundedContext
  | roundNo >= startPerasRoundNo boundedContext
      && roundNo < endPerasRoundNo boundedContext =
      Just (epochContext boundedContext)
  | otherwise =
      Nothing

-- * Peras epoch context resolver (and handle)

-- | A 2 or 3-epoch window of Peras epoch contexts, which can be used to resolve
-- round numbers into their corresponding Peras contexts.
data PerasEpochContextResolver blk
  = -- | The resolver is in an error state, and cannot resolve any round number.
    --
    -- NOTE: this exists to allow for recoverable errors during resolver
    -- initialisation or ticking caused, e.g., by incorrect parameterization.
    PerasEpochContextResolverError
      !String
  | -- | The resolver has a two-epoch window of Peras epoch contexts, which may
    -- be empty if Peras is not enabled in either of these epochs.
    PerasEpochContextResolver
      -- | Previous epoch context
      !(PerasEnabled (BoundedPerasEpochContext blk))
      -- | Current epoch context
      !(PerasEnabled (BoundedPerasEpochContext blk))
      -- | Next epoch context, if within the stabilisation window (see
      -- 'stabilisationWindow' in 'StateSupportsPerasEpochContext' class)
      !(StrictMaybe (PerasEnabled (BoundedPerasEpochContext blk)))

deriving instance
  Show (PerasEpochContext blk) =>
  Show (PerasEpochContextResolver blk)
deriving instance
  Eq (PerasEpochContext blk) =>
  Eq (PerasEpochContextResolver blk)
deriving instance
  NoThunks (PerasEpochContext blk) =>
  NoThunks (PerasEpochContextResolver blk)
deriving instance
  Generic (PerasEpochContextResolver blk)

instance
  ( Typeable blk
  , FromCBOR (PerasVotingCommittee blk)
  ) =>
  FromCBOR (PerasEpochContextResolver blk)
  where
  fromCBOR = do
    len <- decodeListLen
    tag <- fromCBOR @Word8
    case (len, tag) of
      (2, 0) -> do
        reason <- ByteString.unpack <$> fromCBOR
        pure $ PerasEpochContextResolverError reason
      (4, 1) -> do
        prev <- fromCBOR
        curr <- fromCBOR
        mbNext <- decodeStrictMaybe fromCBOR
        pure $ PerasEpochContextResolver prev curr mbNext
      _ ->
        fail $
          "PerasEpochContextResolver: unexpected list length and tag: "
            <> show (len, tag)

instance
  ( Typeable blk
  , ToCBOR (PerasVotingCommittee blk)
  ) =>
  ToCBOR (PerasEpochContextResolver blk)
  where
  toCBOR = \case
    PerasEpochContextResolverError reason ->
      encodeListLen 2
        <> toCBOR (0 :: Word8)
        <> toCBOR (ByteString.pack reason)
    PerasEpochContextResolver prev curr mbNext ->
      encodeListLen 4
        <> toCBOR (1 :: Word8)
        <> toCBOR prev
        <> toCBOR curr
        <> encodeStrictMaybe toCBOR mbNext

instance
  FromCBOR (PerasEpochContextResolver blk) =>
  DecodeDisk blk (PerasEpochContextResolver blk)
  where
  decodeDisk _ccfg = fromCBOR

instance
  ToCBOR (PerasEpochContextResolver blk) =>
  EncodeDisk blk (PerasEpochContextResolver blk)
  where
  encodeDisk _ccfg = toCBOR

-- | An error indicating that a 'PerasEpochContext' could not be found for a
-- given 'PerasRoundNo' in a 'PerasEpochContextResolver'.
data PerasEpochContextNotFoundForRound
  = PerasEpochContextNotFoundForRound
      -- | The round number for which the context could not be found.
      !PerasRoundNo
      -- | Detailed reason for the failure.
      !String
  deriving (Eq, Show, Generic, NoThunks, Exception)

-- | Resolve a 'PerasRoundNo' into its corresponding 'PerasEpochContext' using a
-- 'PerasEpochContextResolver'.
--
-- Fails with 'PerasEpochContextNotFoundForRound' if the round number is not
-- within the bounds of one of the carried epoch contexts, or if the
-- resolver is in an error state.
resolveRoundNo ::
  PerasEpochContextResolver blk ->
  PerasRoundNo ->
  Either PerasEpochContextNotFoundForRound (PerasEpochContext blk)
resolveRoundNo resolver roundNo = case resolver of
  PerasEpochContextResolverError reason ->
    Left $
      PerasEpochContextNotFoundForRound roundNo reason
  PerasEpochContextResolver prev curr mbNext ->
    let eitherNext = maybeToEither "Next epoch context hasn't been prepared" (strictMaybeToMaybe mbNext)
     in case (lookupBounded "current" curr, lookupBounded "previous" prev, lookupBounded "next" =<< eitherNext) of
          -- The round number is within the bounds of the current epoch context
          (Right context, _, _) ->
            Right context
          -- The round number is within the bounds of the previous epoch context
          (_, Right context, _) ->
            Right context
          (_, _, Right context) ->
            Right context
          -- The round number is not within the bounds of either epoch context
          (Left reason1, Left reason2, Left reason3) ->
            Left $
              PerasEpochContextNotFoundForRound
                roundNo
                (reason1 <> "; " <> reason2 <> "; " <> reason3)
 where
  lookupBounded name mbContext = do
    boundedContext <-
      maybeToEither
        ("no " <> name <> " epoch context available because Peras isn't enabled in that epoch")
        (perasEnabledToMaybe mbContext)
    maybeToEither
      ( name
          <> " epoch context available, but roundNo "
          <> show roundNo
          <> " not within "
          <> name
          <> " epoch context bounds ["
          <> show (startPerasRoundNo boundedContext)
          <> ", "
          <> show (endPerasRoundNo boundedContext)
          <> ")"
      )
      (withinEpochContext roundNo boundedContext)

-- | Compute the bounds of the Peras round numbers that are covered by the
-- given 'PerasEpochContextResolver'.
--
-- NOTES:
-- - The lower bound is the start of the left-most (i.e. earliest) enabled epoch
--   context, and the upper bound is the end of the right-most (i.e. latest)
--   one.
-- - The upper bound is exclusive, thus we return an empty range [0,0) when
--   the resolver doesn't cover any Peras round.
-- - Since eras span several epochs, Peras cannot be disabled for a single
--   epoch. Thus, the current epoch context cannot be disabled while both the
--   previous and next ones are enabled (we raise an error if this happens), and
--   the covered rounds always form a contiguous range.
perasEpochContextResolverBounds ::
  PerasEpochContextResolver blk ->
  (PerasRoundNo, PerasRoundNo)
perasEpochContextResolverBounds = \case
  PerasEpochContextResolverError _ ->
    ( 0
    , 0
    )
  PerasEpochContextResolver prev curr mbNext ->
    -- A missing next epoch context covers no rounds, just like a disabled one
    let next = fromSMaybe NoPerasEnabled mbNext
     in case (prev, curr, next) of
          (NoPerasEnabled, NoPerasEnabled, NoPerasEnabled) ->
            ( 0
            , 0
            )
          (NoPerasEnabled, NoPerasEnabled, PerasEnabled nextContext) ->
            ( startPerasRoundNo nextContext
            , endPerasRoundNo nextContext
            )
          (NoPerasEnabled, PerasEnabled currContext, NoPerasEnabled) ->
            ( startPerasRoundNo currContext
            , endPerasRoundNo currContext
            )
          (NoPerasEnabled, PerasEnabled currContext, PerasEnabled nextContext) ->
            ( startPerasRoundNo currContext
            , endPerasRoundNo nextContext
            )
          (PerasEnabled prevContext, NoPerasEnabled, NoPerasEnabled) ->
            ( startPerasRoundNo prevContext
            , endPerasRoundNo prevContext
            )
          (PerasEnabled _, NoPerasEnabled, PerasEnabled _) ->
            error $
              "perasEpochContextResolverBounds: impossible, Peras is disabled in the "
                <> "current epoch but enabled in both the previous and next ones"
          (PerasEnabled prevContext, PerasEnabled currContext, NoPerasEnabled) ->
            ( startPerasRoundNo prevContext
            , endPerasRoundNo currContext
            )
          (PerasEnabled prevContext, PerasEnabled _, PerasEnabled nextContext) ->
            ( startPerasRoundNo prevContext
            , endPerasRoundNo nextContext
            )

-- | A handle to a 'PerasEpochContextResolver' that can be used in 'STM' to
-- resolve round numbers into their corresponding 'PerasEpochContext's.
newtype PerasEpochContextResolverHandle m blk
  = PerasEpochContextResolverHandle
  { getPerasEpochContextResolver :: STM m (PerasEpochContextResolver blk)
  }

-- | A mocked 'PerasEpochContextResolverHandle' that always succeeds by
-- resolving every round number to a fixed given (fixed) 'PerasEpochContext'.
mockPerasEpochContextResolverHandle ::
  ( IOLike m
  , NoThunks (PerasEpochContext blk)
  ) =>
  PerasEpochContext blk ->
  m (PerasEpochContextResolverHandle m blk)
mockPerasEpochContextResolverHandle context = do
  resolverVar <-
    newTVarIO
      ( PerasEpochContextResolver
          NoPerasEnabled
          (PerasEnabled (BoundedPerasEpochContext minBound maxBound context))
          SNothing
      )
  pure $ PerasEpochContextResolverHandle (readTVar resolverVar)

-- | Helper to resolve the epoch context for a given round a pass it to a
-- continuation for further processing.
--
-- NOTE: this function will throw an STM exception if round number cannot be
-- resolved, or if the continuation fails.
withResolvedRoundNo ::
  ( MonadSTM m
  , MonadThrow (STM m)
  , Exception err
  ) =>
  PerasEpochContextResolverHandle m blk ->
  PerasRoundNo ->
  (PerasEpochContext blk -> Either err a) ->
  STM m a
withResolvedRoundNo handle roundNo k = do
  resolver <- getPerasEpochContextResolver handle
  case resolveRoundNo resolver roundNo of
    Left err -> throwSTM err
    Right context ->
      case k context of
        Left err -> throwSTM err
        Right a -> pure a

-- | Like 'verifyPerasVote', but using a 'PerasEpochContextResolverHandle' to
-- resolve the epoch context for the round number of the given vote.
verifyPerasVoteWithHandle ::
  ( MonadSTM m
  , MonadThrow (STM m)
  , BlockSupportsPeras blk
  ) =>
  PerasEpochContextResolverHandle m blk ->
  PerasVote blk ->
  STM m (ValidatedPerasVote blk)
verifyPerasVoteWithHandle handle vote =
  withResolvedRoundNo handle (getPerasVoteRound vote) $ \context ->
    verifyPerasVote context vote

-- | Like 'verifyPerasCert', but using a 'PerasEpochContextResolverHandle' to
-- resolve the epoch context for the round number of the given certificate.
verifyPerasCertWithHandle ::
  ( MonadSTM m
  , MonadThrow (STM m)
  , BlockSupportsPeras blk
  ) =>
  PerasEpochContextResolverHandle m blk ->
  PerasCert blk ->
  STM m (ValidatedPerasCert blk)
verifyPerasCertWithHandle handle cert =
  withResolvedRoundNo handle (getPerasCertRound cert) $ \context ->
    verifyPerasCert context cert

-- | Like 'forgePerasVoteIfEligible', but using a
-- 'PerasEpochContextResolverHandle' to resolve the epoch context for the given
-- round number.
forgePerasVoteIfEligibleWithHandle ::
  ( MonadSTM m
  , MonadThrow (STM m)
  , BlockSupportsPeras blk
  ) =>
  PerasEpochContextResolverHandle m blk ->
  PoolId ->
  PrivateKey (PerasCrypto blk) ->
  PerasRoundNo ->
  Point blk ->
  STM m (Maybe (ValidatedPerasVote blk))
forgePerasVoteIfEligibleWithHandle handle poolId privateKey roundNo point =
  withResolvedRoundNo handle roundNo $ \context ->
    forgePerasVoteIfEligible context poolId privateKey roundNo point

-- * Extracting and resolving Peras epoch contexts from the node state

-- | Type-class for blocks that support constructing a Peras epoch context from
-- their corresponding ledger and header/chain-dep states.
--
-- NOTES:
--
-- * we use the header state as an input to have access to a random nonce so
--   that it's possible to use of a non-deterministic committee selection
--   algorithm.
-- * this class offers to build a 'BoundedPerasEpochContext' (and the
--   'PerasParams' it requires) from either ticked or unticked ledger and header
--   states, via 'mkBoundedPerasEpochContextFromTickedState' and
--   'mkBoundedPerasEpochContextFromUntickedState' respectively. The reason is
--   that the 'ExtLedgerState' now contains a 'PerasState', which itself
--   contains a 'PerasEpochContextResolver' which contains
--  'BoundedPerasEpochContext'(s). Hence, to build the very first
--   'ExtLedgerState', we need to build a 'BoundedPerasEpochContext' out of
--   unticked components.
class
  ( HasHardForkHistory blk
  , IsPerasError (PerasError blk) blk
  , Show (PerasError blk)
  , Show (PerasVotingCommittee blk)
  , Eq (PerasVotingCommittee blk)
  , NoThunks (PerasVotingCommittee blk)
  , Typeable (PerasVotingCommittee blk)
  , FromCBOR (PerasVotingCommittee blk)
  , ToCBOR (PerasVotingCommittee blk)
  , Show (PerasEpochContextResolver blk)
  , Eq (PerasEpochContextResolver blk)
  , NoThunks (PerasEpochContextResolver blk)
  , Typeable (PerasEpochContextResolver blk)
  , FromCBOR (PerasEpochContextResolver blk)
  , ToCBOR (PerasEpochContextResolver blk)
  , EncodeDisk blk (PerasEpochContextResolver blk)
  , DecodeDisk blk (PerasEpochContextResolver blk)
  ) =>
  StateSupportsPerasEpochContext blk
  where
  -- | Epoch-dependent information needed to resolve a 'PerasRoundNo' into its
  -- corresponding 'PerasEpochContext'. In practice, this is always an
  -- 'EpochToPerasRoundInfo', with the exception of the 'HardForkBlock', which
  -- additionally takes advantage of the era index returned by
  -- 'runQueryEraIndexed' to be able to dispatch to the correct era-specific
  -- implementation.
  type MaybeEraIndexedEpochToPerasRoundInfo blk :: Type

  -- | Extract a 'EpochToPerasRoundInfo' the opaque
  -- 'MaybeEraIndexedEpochToPerasRoundInfo' of this block.
  fromMaybeEraIndexedEpochToPerasRoundInfo ::
    proxy blk ->
    MaybeEraIndexedEpochToPerasRoundInfo blk ->
    EpochToPerasRoundInfo

  -- | Inject an era-indexed 'EpochToPerasRoundInfo' into an opaque
  -- 'MaybeEraIndexedEpochToPerasRoundInfo' of this block.
  toMaybeEraIndexedEpochToPerasRoundInfo ::
    proxy blk ->
    EraIndexed (HardForkIndices blk) EpochToPerasRoundInfo ->
    MaybeEraIndexedEpochToPerasRoundInfo blk

  -- | Derive parameters from an unticked concrete ledger state.
  mkPerasParamsFromLedger ::
    LedgerConfig blk ->
    LedgerState blk EmptyMK ->
    Either String (PerasParams blk)

  -- | Derive parameters from a ticked concrete ledger state.
  mkPerasParamsFromTickedLedger ::
    LedgerConfig blk ->
    Ticked LedgerState blk EmptyMK ->
    Either String (PerasParams blk)

  -- | Create a bounded epoch context from a given epoch-to-round info, using
  -- the ticked ledger and header states.
  mkBoundedPerasEpochContextFromTickedState ::
    MaybeEraIndexedEpochToPerasRoundInfo blk ->
    PerasParams blk ->
    Ticked LedgerState blk EmptyMK ->
    Ticked (HeaderState blk) ->
    Either String (BoundedPerasEpochContext blk)

  -- | Create a bounded epoch context from a given epoch-to-round info, using
  -- the unticked ledger and header states.
  mkBoundedPerasEpochContextFromUntickedState ::
    MaybeEraIndexedEpochToPerasRoundInfo blk ->
    PerasParams blk ->
    LedgerState blk EmptyMK ->
    HeaderState blk ->
    Either String (BoundedPerasEpochContext blk)

  -- | Number of slots before the start of the next epoch from which on the
  -- candidate nonce for the next epoch is stabilised (i.e. no longer updated
  -- by applying new blocks).
  --
  -- This is @praosRandomnessStabilisationWindow@ for blocks of eras supporting
  -- Peras (currently only Dijkstra), and @0@ (i.e. never stabilised) for any
  -- other block, including Praos-based ones from eras without Peras.
  --
  -- The header state parameter is actually used as a glorified proxy,
  -- (its actual value is not used), that has the advantage of carrying the era
  -- information that the HardForkBlock needs to dispatch properly.
  stabilisationWindow ::
    ConsensusConfig (BlockProtocol blk) ->
    HeaderState blk ->
    Word64

-- | Initialize a 'PerasEpochContextResolver' from an unticked ledger and header
-- state.
-- The header state is used to obtain the current slot/epoch.
--
-- See the documentation of 'StateSupportsPerasEpochContext' for why this
-- requires constructing epoch contexts from unticked states.
--
-- If the chain tip is already within the 'stabilisationWindow' of its epoch,
-- the next epoch context is prepared too, as a resolver updated block by block
-- would have done by then.
initPerasEpochContextResolverFromUntickedState ::
  forall blk.
  StateSupportsPerasEpochContext blk =>
  TopLevelConfig blk ->
  LedgerState blk EmptyMK ->
  HeaderState blk ->
  PerasEpochContextResolver blk
initPerasEpochContextResolverFromUntickedState
  cfg
  ledgerState
  headerState =
    -- NOTE: the resolver is created from scratch here, so we don't have any
    -- information about Peras for the previous epoch (there might not even be
    -- a previous epoch if we are bootstrapping from Genesis). Hence, using
    -- 'NoPerasEnabled' for the previous epoch context is the only safe option.
    case chainTipSlot of
      Origin ->
        -- No block has been applied yet, so there is no epoch to build a
        -- context for.
        PerasEpochContextResolverError
          "Chain tip slot is at the origin; cannot initialize a proper Peras epoch context resolver."
      NotOrigin slotNo ->
        -- If any error (i.e. 'Left') arises in the following block, embed it
        -- into a 'PerasEpochContextResolverError' constructor.
        either PerasEpochContextResolverError id $ do
          -- Resolve the epoch of the chain tip into its Peras round range
          eraIndexedEpochToPerasRoundInfo <-
            first show $ resolveEpochToRoundInfo slotNo
          -- Check whether Peras is enabled in the era of that epoch
          case collapseEraIndexed eraIndexedEpochToPerasRoundInfo of
            NoPerasEnabled ->
              let initResolver = PerasEpochContextResolver NoPerasEnabled NoPerasEnabled SNothing
               in Right $
                    -- 'preparePerasEpochContextForNextEpochIfWithinStabWin'
                    -- is given 'Origin' as the slot of the previously applied
                    -- block. This does not mean that the chain is empty: it
                    -- just means that no previous block could have prepared the
                    -- next epoch context already.
                    --
                    -- NOTE: we call this function even in the 'NoPerasEnabled'
                    -- case, because 'chainTipSlot' could be at the very end of
                    -- a Peras-disabled era, where the next era is close enough
                    -- for stabilisation, and is Peras-enabled.
                    preparePerasEpochContextForNextEpochIfWithinStabWin
                      cfg
                      ledgerState
                      headerState
                      Origin
                      slotNo
                      initResolver
            PerasEnabled eiEpochToPerasRoundInfo -> do
              -- Derive the Peras parameters from the unticked ledger state
              params <-
                mkPerasParamsFromLedger (configLedger cfg) ledgerState
              -- Build the bounded epoch context of the chain tip epoch from
              -- the unticked ledger and header states
              boundedContext <-
                mkBoundedPerasEpochContextFromUntickedState
                  ( toMaybeEraIndexedEpochToPerasRoundInfo
                      (Proxy @blk)
                      eiEpochToPerasRoundInfo
                  )
                  params
                  ledgerState
                  headerState
              -- Wrap it into a fresh resolver
              let initResolver = PerasEpochContextResolver NoPerasEnabled (PerasEnabled boundedContext) SNothing
               in Right $
                    -- 'preparePerasEpochContextForNextEpochIfWithinStabWin'
                    -- is given 'Origin' as the slot of the previously applied
                    -- block. This does not mean that the chain is empty: it
                    -- just means that no previous block could have prepared the
                    -- next epoch context already.
                    preparePerasEpochContextForNextEpochIfWithinStabWin
                      cfg
                      ledgerState
                      headerState
                      Origin
                      slotNo
                      initResolver
   where
    chainTipSlot =
      fmap annTipSlotNo (headerStateTip headerState)
    timeResolutionContext =
      TimeResolutionContext (configLedger cfg) ledgerState
    resolveEpochToRoundInfo slotNo = do
      (epochNo, _) <-
        runQueryWithContext
          timeResolutionContext
          (slotToEpoch' slotNo)
      runQueryEraIndexedWithContext
        timeResolutionContext
        (epochToPerasRoundInfo epochNo)

-- | Tick a 'PerasEpochContextResolver' to a target 'SlotNo'.
--
-- NOTE: To avoid circular dependencies, this function uses a deconstructed
-- 'ExtLedgerState' instead of the 'ExtLedgerState' itself.
tickPerasEpochContextResolver ::
  forall blk.
  StateSupportsPerasEpochContext blk =>
  LedgerConfig blk ->
  -- | The fields needed from the previous 'ExtLedgerState' (before ticking)
  (PerasEpochContextResolver blk, LedgerState blk EmptyMK, HeaderState blk) ->
  -- | Target 'SlotNo' and fields of the 'Ticked ExtLedgerState' ticked to it
  (SlotNo, Ticked LedgerState blk EmptyMK, Ticked (HeaderState blk)) ->
  PerasEpochContextResolver blk
tickPerasEpochContextResolver
  ledgerConfig
  (perasEpochContextResolver, ledgerState, headerState)
  (targetSlot, tickedLedger, tickedHeader) =
    case ( isNextEpoch
             timeResolutionContext
             chainTipSlot
             targetSlot
         ) of
      Left err ->
        -- This shouldn't happen under normal circumstances
        PerasEpochContextResolverError (show err)
      Right SameEpoch ->
        -- No epoch boundary was crossed: keep the current resolver as is.
        perasEpochContextResolver
      Right (NextEpoch eraIndexedEpochToPerasRoundInfo) ->
        -- Exactly one epoch boundary was crossed: advance the resolver
        -- incrementally by one step (sliding window; the current context
        -- becomes the previous one, the next one, if prepared, becomes the
        -- current one).
        case perasEpochContextResolver of
          -- The next epoch context has already been prepared => switch to it,
          -- unless it doesn't match the epoch actually entered, in which case
          -- the resolver goes into its error state
          PerasEpochContextResolver _prevEpochContext currEpochContext (SJust nextEpochContext) ->
            case checkPreparedEpochContext nextEpochContext eraIndexedEpochToPerasRoundInfo of
              Left err ->
                PerasEpochContextResolverError err
              Right () ->
                PerasEpochContextResolver
                  currEpochContext
                  nextEpochContext
                  SNothing
          -- The next epoch context hasn't been prepared => build it from the
          -- ticked state and slide the window forward
          PerasEpochContextResolver _prevEpochContext currEpochContext SNothing ->
            buildAndEmbedBoundedPerasEpochContextWith
              ( \newEpochContext ->
                  PerasEpochContextResolver
                    currEpochContext
                    newEpochContext
                    SNothing
              )
              eraIndexedEpochToPerasRoundInfo
          -- The previous resolver is in an error state => re-initialise the
          -- window, leaving the previous epoch context disabled
          PerasEpochContextResolverError{} ->
            buildAndEmbedBoundedPerasEpochContextWith
              ( \newEpochContext ->
                  PerasEpochContextResolver
                    NoPerasEnabled
                    newEpochContext
                    SNothing
              )
              eraIndexedEpochToPerasRoundInfo
      Right (ManyEpochsCrossed eraIndexedEpochToPerasRoundInfo) ->
        -- More than one epoch boundary was crossed at once, which is only
        -- possible when the chain skips one or more entire epochs (e.g. a
        -- sparse/empty chain, or a node ticking its ledger far ahead of its
        -- tip). The sliding window cannot be advanced incrementally
        -- across the gap, so we re-initialise it at the target epoch. Since we
        -- cannot faithfully build a context for the previous (gap) epoch, using
        -- 'NoPerasEnabled' for it is the only safe option.
        --
        -- NOTE: this should be an impossible case in production, as we
        -- expect at least one block per epoch. However, we still need to
        -- handle this case in a way that doesn't break the more lenient
        -- test suites, where we might tick the ledger far ahead of its tip.
        -- See: https://github.com/tweag/cardano-peras/issues/260
        buildAndEmbedBoundedPerasEpochContextWith
          ( \newEpochContext ->
              PerasEpochContextResolver
                NoPerasEnabled
                newEpochContext
                SNothing
          )
          eraIndexedEpochToPerasRoundInfo
   where
    chainTipSlot =
      fmap annTipSlotNo (headerStateTip headerState)
    timeResolutionContext =
      TimeResolutionContext ledgerConfig ledgerState

    -- Build the Peras params out of the ticked ledger state and use them to
    -- then construct a bounded Peras epoch context for the target epoch.
    -- The resulting bounded Peras epoch context is then transformed into a
    -- Peras epoch context resolver using the supplied embedding function.
    --
    -- NOTE: the embedding function allows us to share the same logic depending
    -- on whether we are creating a fresh epoch context resolver or advancing an
    -- existing one.
    buildAndEmbedBoundedPerasEpochContextWith ::
      (PerasEnabled (BoundedPerasEpochContext blk) -> PerasEpochContextResolver blk) ->
      EraIndexed (HardForkIndices blk) (PerasEnabled EpochToPerasRoundInfo) ->
      PerasEpochContextResolver blk
    buildAndEmbedBoundedPerasEpochContextWith embedF eraIndexedEpochToPerasRoundInfo =
      case collapseEraIndexed eraIndexedEpochToPerasRoundInfo of
        PerasEnabled eiEpochToPerasRoundInfo ->
          case mkPerasParamsFromTickedLedger ledgerConfig tickedLedger of
            Left err ->
              PerasEpochContextResolverError err
            Right params ->
              case mkBoundedPerasEpochContextFromTickedState
                ( toMaybeEraIndexedEpochToPerasRoundInfo
                    (Proxy @blk)
                    eiEpochToPerasRoundInfo
                )
                params
                tickedLedger
                tickedHeader of
                Left err ->
                  PerasEpochContextResolverError err
                Right boundedContext ->
                  embedF (PerasEnabled boundedContext)
        NoPerasEnabled ->
          embedF NoPerasEnabled

    -- Check that a prepared next epoch context matches the epoch actually
    -- entered, i.e. that Peras is either disabled in both, or enabled in both
    -- with the same range of rounds.
    checkPreparedEpochContext ::
      PerasEnabled (BoundedPerasEpochContext blk) ->
      EraIndexed (HardForkIndices blk) (PerasEnabled EpochToPerasRoundInfo) ->
      Either String ()
    checkPreparedEpochContext preparedEpochContext eraIndexedEpochToPerasRoundInfo
      | preparedRounds == enteredRounds =
          Right ()
      | otherwise =
          Left $
            "tickPerasEpochContextResolver: when ticking to "
              <> show targetSlot
              <> ", the prepared next epoch context ("
              <> describeRounds preparedRounds
              <> ") doesn't match the epoch actually entered ("
              <> describeRounds enteredRounds
              <> ")"
     where
      preparedRounds =
        (\context -> (startPerasRoundNo context, endPerasRoundNo context))
          <$> perasEnabledToMaybe preparedEpochContext
      enteredRounds =
        (\info -> (etpriEpochStartPerasRound info, etpriEpochEndPerasRound info))
          <$> perasEnabledToMaybe (forgetEraIndex eraIndexedEpochToPerasRoundInfo)
      describeRounds =
        maybe
          "Peras disabled"
          (\(start, end) -> "rounds [" <> show start <> ", " <> show end <> ")")

-- | Add the Peras epoch context of the next epoch to the
-- 'PerasEpochContextResolver', once the candidate nonce for the next epoch is
-- stabilised, i.e. when applying the first block of an epoch to fall within
-- the last 'stabilisationWindow' slots of that epoch.
--
-- NOTE: to avoid circular dependencies, this function takes the
-- 'TopLevelConfig' (i.e. the contents of the config of the 'ExtLedgerState')
-- instead of the config of the 'ExtLedgerState' itself.
--
-- TODO: this is a placeholder, implement the actual update.
preparePerasEpochContextForNextEpoch ::
  TopLevelConfig blk ->
  -- | Ledger state resulting from applying that block
  LedgerState blk mk ->
  -- | Header state resulting from applying that block
  HeaderState blk ->
  -- | First slot of the next epoch
  SlotNo ->
  -- | Peras round info for the next epoch
  PerasEnabled EpochToPerasRoundInfo ->
  PerasEpochContextResolver blk ->
  PerasEpochContextResolver blk
preparePerasEpochContextForNextEpoch _cfg _ledgerState _headerState _firstSlotNextEpoch _nextEpochToPerasRoundInfo = id

-- | Apply 'preparePerasEpochContextForNextEpoch' to the
-- 'PerasEpochContextResolver' if the applied block is the first block of its
-- epoch to fall within the 'stabilisationWindow', i.e. the first block after
-- which the candidate nonce for the next epoch is stabilised.
--
-- NOTE: this must be used both when applying and reapplying blocks, so that
-- both result in the same 'PerasState'.
preparePerasEpochContextForNextEpochIfWithinStabWin ::
  forall blk mk.
  StateSupportsPerasEpochContext blk =>
  TopLevelConfig blk ->
  -- | Ledger state resulting from applying the block (for time resolution)
  LedgerState blk mk ->
  -- | Header state resulting from applying the block
  HeaderState blk ->
  -- | SlotNo of the previously applied block
  WithOrigin SlotNo ->
  -- | Slot of the applied block
  SlotNo ->
  PerasEpochContextResolver blk ->
  PerasEpochContextResolver blk
preparePerasEpochContextForNextEpochIfWithinStabWin
  cfg
  ledgerState
  headerState
  woPrevBlockSlot
  slot
  resolver
    -- With a window of 0, the candidate nonce never stabilises, since
    -- @slot +* Duration 0 < firstSlotNextEpoch@ always holds: skip the time
    -- resolution entirely.
    | window == 0 = resolver
    | otherwise =
        case getQryData of
          Left err ->
            -- This shouldn't happen under normal circumstances
            PerasEpochContextResolverError (show err)
          Right (currentEpochNo, woPrevBlockSlotAndEpochNo, firstSlotNextEpoch, nextEpochToPerasRoundInfo) ->
            if shouldPrepare currentEpochNo woPrevBlockSlotAndEpochNo firstSlotNextEpoch
              then
                preparePerasEpochContextForNextEpoch
                  cfg
                  ledgerState
                  headerState
                  firstSlotNextEpoch
                  nextEpochToPerasRoundInfo
                  resolver
              else
                resolver
   where
    window = stabilisationWindow (configConsensus cfg) headerState

    timeResolutionContext = TimeResolutionContext (configLedger cfg) ledgerState

    -- \| Get information about the current epoch, the previous block's slot and
    -- epoch, first slot of the next epoch, and next 'EpochToPerasRoundInfo'.
    --
    -- These queries below may not succeed in the same era, hence the need for
    -- running them separately.
    getQryData = do
      currentEpochNo@(EpochNo rawCurrentEpochNo) <-
        runQueryWithContext timeResolutionContext $
          fst <$> slotToEpoch' slot
      woPrevBlockSlotAndEpochNo <-
        traverse
          ( \prevSlot -> runQueryWithContext timeResolutionContext $ do
              prevEpochNo <- fst <$> slotToEpoch' prevSlot
              pure (prevSlot, prevEpochNo)
          )
          woPrevBlockSlot
      let nextEpoch = EpochNo $ rawCurrentEpochNo + 1
      (firstSlotNextEpoch, nextEpochToPerasRoundInfo) <-
        runQueryWithContext timeResolutionContext $ do
          firstSlot <- epochToSlot' nextEpoch
          peEpochToPerasRoundInfo <- epochToPerasRoundInfo nextEpoch
          pure (firstSlot, peEpochToPerasRoundInfo)
      pure (currentEpochNo, woPrevBlockSlotAndEpochNo, firstSlotNextEpoch, nextEpochToPerasRoundInfo)

    -- \| Determine whether the resolver should prepare the context for the next
    -- epoch depending on the queried data.
    shouldPrepare currentEpochNo woPrevBlockSlotAndEpochNo firstSlotNextEpoch =
      -- Same condition as the one under which @reupdateChainDepStatePolyPraos@
      -- updates the candidate nonce when applying a block at slot @s@.
      let stillEvolvingAt s = s +* Duration window < firstSlotNextEpoch
       in case woPrevBlockSlotAndEpochNo of
            Origin ->
              -- No earlier block is known to the resolver: either this is the
              -- first block of the chain, or the resolver has just been created
              -- from a state whose tip is this block (see
              -- 'initPerasEpochContextResolverFromUntickedState'). Either way,
              -- no earlier block of its epoch can have triggered the update of
              -- this resolver already, just like when the previous block is
              -- from an earlier epoch: the update is triggered iff the
              -- candidate nonce is already stabilised at the slot of this
              -- block.
              not (stillEvolvingAt slot)
            NotOrigin (prevBlockSlot, prevBlockEpochNo) ->
              if prevBlockEpochNo == currentEpochNo
                then
                  -- The previous block is from the current epoch (so
                  -- 'stillEvolvingAt' is meaningful for its slot): this block
                  -- is the first one after stabilisation iff the candidate
                  -- nonce was still evolving at the previous block, but no
                  -- longer is at this one.
                  stillEvolvingAt prevBlockSlot && not (stillEvolvingAt slot)
                else
                  -- The previous block is from an earlier epoch, so, as in the
                  -- 'Origin' case, no earlier block of the current epoch can
                  -- have triggered the update already: this block is the first
                  -- one after stabilisation iff the candidate nonce is no
                  -- longer evolving at its slot.
                  not (stillEvolvingAt slot)

-- | Swap the positions of the 'EraIndexed' and 'PerasEnabled' wrappers, so we
-- can directly pattern-match on the 'PerasEnabled' information.
collapseEraIndexed ::
  EraIndexed xs (PerasEnabled a) ->
  PerasEnabled (EraIndexed xs a)
collapseEraIndexed (EraIndexed ns) = case go ns of
  PerasEnabled ns' -> PerasEnabled (EraIndexed ns')
  NoPerasEnabled -> NoPerasEnabled
 where
  go :: NS (K (PerasEnabled a)) xs' -> PerasEnabled (NS (K a) xs')
  go (Z (K pea)) = case pea of
    PerasEnabled a -> PerasEnabled (Z (K a))
    NoPerasEnabled -> NoPerasEnabled
  go (S r) = case go r of
    PerasEnabled r' -> PerasEnabled (S r')
    NoPerasEnabled -> NoPerasEnabled

-- * Time resolution

-- | Data needed to run time-dependent queries.
--
-- NOTE: this is existential on the 'MapKind' of the ledger state, as we really
-- don't care about it for the purpose of time resolution.
data TimeResolutionContext blk where
  TimeResolutionContext ::
    forall blk mk.
    LedgerConfig blk ->
    LedgerState blk mk ->
    TimeResolutionContext blk

-- | Wrapper over 'runQuery' that uses a 'TimeResolutionContext' to build a
-- 'Summary'.
runQueryWithContext ::
  HasHardForkHistory blk =>
  TimeResolutionContext blk ->
  Qry a ->
  Either PastHorizonException a
runQueryWithContext (TimeResolutionContext cfg state) qry =
  runQuery qry (hardForkSummary cfg state)

-- | Wrapper over 'runQueryEraIndexed' that uses a 'TimeResolutionContext' to
-- build a 'Summary'.
runQueryEraIndexedWithContext ::
  HasHardForkHistory blk =>
  TimeResolutionContext blk ->
  Qry a ->
  Either PastHorizonException (EraIndexed (HardForkIndices blk) a)
runQueryEraIndexedWithContext (TimeResolutionContext cfg state) qry =
  runQueryEraIndexed qry (hardForkSummary cfg state)

-- | A handle to an STM action that returns a 'TimeResolutionContext'.
newtype TimeResolutionContextHandle m blk
  = TimeResolutionContextHandle
  { getTimeResolutionContext :: STM m (TimeResolutionContext blk)
  }

-- | Helper to run a time-dependent query using a 'TimeResolutionContextHandle'.
runQueryWithContextHandle ::
  (HasHardForkHistory blk, MonadSTM m) =>
  TimeResolutionContextHandle m blk ->
  Qry a ->
  STM m (Either PastHorizonException a)
runQueryWithContextHandle handle qry = do
  context <- getTimeResolutionContext handle
  pure (runQueryWithContext context qry)

-- * Next-epoch detection

-- | The outcome of comparing the epoch of a previous slot with the epoch of a
-- target slot when ticking the ledger, discriminated by how many epoch
-- boundaries were crossed. This drives how the Peras epoch-context resolver is
-- updated.
data EpochCrossing a
  = -- | The target slot is in the same epoch as the previous slot: no epoch
    -- boundary was crossed.
    SameEpoch
  | -- | Exactly one epoch boundary was crossed. The resolver can be advanced
    -- incrementally (the current context becomes the previous one).
    NextEpoch !a
  | -- | More than one epoch boundary was crossed at once, i.e. the chain
    -- skipped one or more entire epochs. This is only possible for a
    -- sparse/empty chain, or when ticking the ledger far ahead of its tip. The
    -- two-epoch window cannot be advanced incrementally across the gap, so the
    -- resolver must be re-initialised at the target epoch instead.
    ManyEpochsCrossed !a
  deriving (Show, Functor, Foldable, Traversable)

-- | Errors that can occur when detecting whether a target slot is in the next
-- epoch compared to a previous slot.
data DetectNextEpochError
  = -- | Target slot is past the horizon of the given time resolution context.
    DetectNextEpochPastHorizonError
      PastHorizonException
  | -- | Target slot is in the past compared to the previous slot.
    DetectNextEpochNewSlotInPast
      -- Previous slot.
      !SlotNo
      -- Epoch of the previous slot.
      !EpochNo
      -- Target slot.
      !SlotNo
      -- Epoch of the target slot.
      !EpochNo
  deriving (Show, Exception)

-- | Determine whether a target slot is in the next epoch compared to a previous
-- slot, and if so, how many epoch boundaries were crossed.
isNextEpoch ::
  HasHardForkHistory blk =>
  TimeResolutionContext blk ->
  WithOrigin SlotNo ->
  SlotNo ->
  Either
    DetectNextEpochError
    ( EpochCrossing
        ( EraIndexed
            (HardForkIndices blk)
            (PerasEnabled EpochToPerasRoundInfo)
        )
    )
isNextEpoch context mbPrevSlot nextSlot = do
  resolveEpochCrossing >>= traverse resolvePerasInfoForEpoch
 where
  slotToEpochOrError slot =
    bimap DetectNextEpochPastHorizonError fst $
      runQueryWithContext context $
        slotToEpoch' slot

  resolvePerasInfoForEpoch epochNo =
    bimap DetectNextEpochPastHorizonError id $
      runQueryEraIndexedWithContext context (epochToPerasRoundInfo epochNo)

  resolveEpochCrossing =
    case mbPrevSlot of
      Origin -> do
        nextEpoch <- slotToEpochOrError nextSlot
        if
          | EpochNo 0 <- nextEpoch ->
              Right (NextEpoch nextEpoch)
          | otherwise ->
              Right (ManyEpochsCrossed nextEpoch)
      NotOrigin prevSlot -> do
        prevEpoch <- slotToEpochOrError prevSlot
        nextEpoch <- slotToEpochOrError nextSlot
        if
          | prevEpoch == nextEpoch ->
              Right SameEpoch
          | prevEpoch < nextEpoch ->
              if EpochNo (unEpochNo prevEpoch + 1) == nextEpoch
                then Right (NextEpoch nextEpoch)
                else Right (ManyEpochsCrossed nextEpoch)
          | otherwise ->
              Left
                ( DetectNextEpochNewSlotInPast
                    prevSlot
                    prevEpoch
                    nextSlot
                    nextEpoch
                )
