{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans -Wno-x-ord-preserving-coercions #-}
#if __GLASGOW_HASKELL__ < 908
{-# OPTIONS_GHC -Wno-unrecognised-warning-flags #-}
#endif

module Ouroboros.Consensus.Shelley.Ledger.Ledger
  ( LedgerState (..)
  , LedgerTables (..)
  , ShelleyBasedEra (..)
  , ShelleyTip (..)
  , ShelleyTransition (..)
  , Ticked (..)
  , castShelleyTip
  , shelleyLedgerTipPoint
  , shelleyTipToPoint

    -- * Ledger config
  , ShelleyLedgerConfig (..)
  , ShelleyPartialLedgerConfig (..)
  , mkShelleyLedgerConfig
  , shelleyEraParams
  , shelleyEraParamsNeverHardForks
  , shelleyLedgerGenesis

    -- * Auxiliary
  , ShelleyLedgerEvent (..)
  , ShelleyReapplyException (..)
  , getPParams

    -- * Serialisation
  , decodeShelleyAnnTip
  , decodeShelleyLedgerState
  , encodeShelleyAnnTip
  , encodeShelleyHeaderState
  , encodeShelleyLedgerState

    -- * Low-level UTxO manipulations
  , slUtxoL
  , BigEndianTxIn (..)
  ) where

import qualified Cardano.Ledger.BaseTypes as SL (TxIx (..), epochInfoPure, strictMaybeToMaybe)
import Cardano.Ledger.BaseTypes.NonZero (unNonZero)
import Cardano.Ledger.Binary.Decoding
  ( DecCBOR (decCBOR)
  , DecoderError (..)
  , decShareCBOR
  , decodeFullAnnotator
  , decodeMap
  , decodeMemPack
  , internsFromMap
  )
import Cardano.Ledger.Binary.Encoding
  ( encodeMap
  , encodeMemPack
  , toPlainEncoding
  )
import Cardano.Ledger.Binary.Plain
  ( FromCBOR (..)
  , ToCBOR (..)
  , enforceSize
  )
import qualified Cardano.Ledger.Block as Core
import Cardano.Ledger.Core
  ( Era
  , eraDecoder
  , ppMaxBHSizeL
  , ppMaxTxSizeL
  )
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Dijkstra
  ( InvalidEndorserBlockReferences (..)
  , applyEndorserBlockNoValidation
  )
import qualified Cardano.Ledger.Dijkstra as Dijkstra (DijkstraApplyBlock (..))
import Cardano.Ledger.Dijkstra.Block.Endorser (EbTransactions (..), EraEndorserBlock (..))
import qualified Cardano.Ledger.Dijkstra.Rules as Dijkstra
import Cardano.Ledger.Hashes (extractHash)
import qualified Cardano.Ledger.Shelley.API as SL
import qualified Cardano.Ledger.Shelley.Governance as SL
import qualified Cardano.Ledger.Shelley.LedgerState as SL
import qualified Cardano.Ledger.State as SL
import Cardano.Protocol.Crypto (StandardCrypto)
import qualified Cardano.Protocol.Leios.BlockHeader as LeiosLedger
import Cardano.Slotting.EpochInfo
import Codec.CBOR.Decoding (Decoder)
import qualified Codec.CBOR.Decoding as CBOR
import Codec.CBOR.Encoding (Encoding)
import qualified Codec.CBOR.Encoding as CBOR
import Codec.Serialise (decode, encode)
import Control.Arrow (left, second)
import qualified Control.Exception as Exception
import Control.Monad.Except
import qualified Control.State.Transition.Extended as STS
import Data.Bifoldable (bifoldMap)
import qualified Data.ByteString.Lazy as Lazy
import Data.Coerce
import Data.Functor.Identity
import qualified Data.List.NonEmpty as NE
import Data.MemPack
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text as Text
import Data.Word
import GHC.Generics (Generic)
import GHC.Stack (callStack)
import Lens.Micro
import Lens.Micro.Extras (view)
import NoThunks.Class (NoThunks (..))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.HardFork.Abstract
import Ouroboros.Consensus.HardFork.Combinator.PartialConfig
import qualified Ouroboros.Consensus.HardFork.History as HardFork
import Ouroboros.Consensus.HardFork.History.EraParams (EraParams (..))
import Ouroboros.Consensus.HardFork.History.Util
import Ouroboros.Consensus.HardFork.Simple
import Ouroboros.Consensus.HeaderValidation
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.CommonProtocolParams
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.SupportsPeras (LedgerStateSupportsPeras (..))
import Ouroboros.Consensus.Ledger.Tables.Utils
import Ouroboros.Consensus.Leios.Types
  ( LeiosPoint (..)
  , LeiosTx (..)
  , Serialised (..)
  , SerialisedEndorserBlock (..)
  )
import Ouroboros.Consensus.Protocol.Ledger.Util (isNewEpoch)
import Ouroboros.Consensus.Shelley.Eras (LeiosEraDict (..), ShelleyBasedEra (..))
import Ouroboros.Consensus.Shelley.Ledger.Block
import Ouroboros.Consensus.Shelley.Ledger.Config
import Ouroboros.Consensus.Shelley.Ledger.Protocol ()
import Ouroboros.Consensus.Shelley.Protocol.Abstract
  ( EnvelopeCheckError
  , ShelleyProtocolHeader
  , envelopeChecks
  )
import Ouroboros.Consensus.Util
import Ouroboros.Consensus.Util.CBOR (decodeWithOrigin, encodeWithOrigin)
import Ouroboros.Consensus.Util.IndexedMemPack

{-------------------------------------------------------------------------------
  Config
-------------------------------------------------------------------------------}

data ShelleyLedgerConfig era = ShelleyLedgerConfig
  { shelleyLedgerCompactGenesis :: !CompactGenesis
  , shelleyLedgerGlobals :: !SL.Globals
  -- ^ Derived from 'shelleyLedgerGenesis' but we store a cached version
  -- because it used very often.
  , shelleyLedgerTranslationContext :: !(Core.TranslationContext era)
  }
  deriving Generic

deriving instance
  (NoThunks (Core.TranslationContext era), Era era) =>
  NoThunks (ShelleyLedgerConfig era)

deriving instance Show (Core.TranslationContext era) => Show (ShelleyLedgerConfig era)

shelleyLedgerGenesis :: ShelleyLedgerConfig era -> SL.ShelleyGenesis
shelleyLedgerGenesis = getCompactGenesis . shelleyLedgerCompactGenesis

shelleyEraParams ::
  ShelleyBasedEra era =>
  SL.ShelleyGenesis ->
  Proxy era ->
  HardFork.EraParams
shelleyEraParams genesis proxyEra =
  HardFork.EraParams
    { eraEpochSize = SL.sgEpochLength genesis
    , eraSlotLength = mkSlotLength $ SL.fromNominalDiffTimeMicro $ SL.sgSlotLength genesis
    , eraSafeZone = HardFork.StandardSafeZone stabilityWindow
    , eraGenesisWin = GenesisWindow stabilityWindow
    , eraPerasRoundLength = getShelleyEraPerasRoundLength proxyEra
    }
 where
  stabilityWindow =
    SL.computeStabilityWindow
      (unNonZero $ SL.sgSecurityParam genesis)
      (SL.sgActiveSlotCoeff genesis)

-- | Separate variant of 'shelleyEraParams' to be used for a Shelley-only chain.
shelleyEraParamsNeverHardForks ::
  SL.ShelleyGenesis ->
  HardFork.PerasEnabled PerasRoundLength ->
  HardFork.EraParams
shelleyEraParamsNeverHardForks genesis perasRoundLength =
  HardFork.EraParams
    { eraEpochSize = SL.sgEpochLength genesis
    , eraSlotLength = mkSlotLength $ SL.fromNominalDiffTimeMicro $ SL.sgSlotLength genesis
    , eraSafeZone = HardFork.UnsafeIndefiniteSafeZone
    , eraGenesisWin = GenesisWindow stabilityWindow
    , eraPerasRoundLength = perasRoundLength
    }
 where
  stabilityWindow =
    SL.computeStabilityWindow
      (unNonZero $ SL.sgSecurityParam genesis)
      (SL.sgActiveSlotCoeff genesis)

mkShelleyLedgerConfig ::
  SL.ShelleyGenesis ->
  Core.TranslationContext era ->
  EpochInfo (Except HardFork.PastHorizonException) ->
  ShelleyLedgerConfig era
mkShelleyLedgerConfig genesis transCtxt epochInfo =
  ShelleyLedgerConfig
    { shelleyLedgerCompactGenesis = compactGenesis genesis
    , shelleyLedgerGlobals =
        SL.mkShelleyGlobals
          genesis
          (hoistEpochInfo (left (Text.pack . show) . runExcept) epochInfo)
    , shelleyLedgerTranslationContext = transCtxt
    }

type instance LedgerCfg LedgerState (ShelleyBlock proto era) = ShelleyLedgerConfig era

data ShelleyPartialLedgerConfig era = ShelleyPartialLedgerConfig
  { shelleyLedgerConfig :: !(ShelleyLedgerConfig era)
  -- ^ We cache the non-partial ledger config containing a dummy
  -- 'EpochInfo' that needs to be replaced with the correct one.
  --
  -- We do this to avoid recomputing the ledger config each time
  -- 'completeLedgerConfig' is called, as 'mkShelleyLedgerConfig' does
  -- some rather expensive computations that shouldn't be repeated too
  -- often (e.g., 'sgActiveSlotCoeff').
  , shelleyTriggerHardFork :: !TriggerHardFork
  }
  deriving Generic

deriving instance Show (ShelleyLedgerConfig era) => Show (ShelleyPartialLedgerConfig era)

deriving instance
  (NoThunks (Core.TranslationContext era), Core.Era era) =>
  NoThunks (ShelleyPartialLedgerConfig era)

instance ShelleyCompatible proto era => HasPartialLedgerConfig (ShelleyBlock proto era) where
  type PartialLedgerConfig (ShelleyBlock proto era) = ShelleyPartialLedgerConfig era

  -- Replace the dummy 'EpochInfo' with the real one
  completeLedgerConfig _ epochInfo (ShelleyPartialLedgerConfig cfg _) =
    cfg
      { shelleyLedgerGlobals =
          (shelleyLedgerGlobals cfg)
            { SL.epochInfo =
                hoistEpochInfo
                  (runExcept . withExceptT (T.pack . show))
                  epochInfo
            }
      }

{-------------------------------------------------------------------------------
  LedgerState
-------------------------------------------------------------------------------}

data ShelleyTip proto era = ShelleyTip
  { shelleyTipSlotNo :: !SlotNo
  , shelleyTipBlockNo :: !BlockNo
  , shelleyTipHash :: !(HeaderHash (ShelleyBlock proto era))
  }
  deriving (Eq, Show, Generic, NoThunks)

shelleyTipToPoint :: WithOrigin (ShelleyTip proto era) -> Point (ShelleyBlock proto era)
shelleyTipToPoint Origin = GenesisPoint
shelleyTipToPoint (NotOrigin tip) =
  BlockPoint
    (shelleyTipSlotNo tip)
    (shelleyTipHash tip)

castShelleyTip :: ShelleyTip proto era -> ShelleyTip proto' era'
castShelleyTip (ShelleyTip sn bn hh) =
  ShelleyTip
    { shelleyTipSlotNo = sn
    , shelleyTipBlockNo = bn
    , shelleyTipHash = coerce hh
    }

data instance LedgerState (ShelleyBlock proto era) mk = ShelleyLedgerState
  { shelleyLedgerTip :: !(WithOrigin (ShelleyTip proto era))
  , shelleyLedgerState :: !(SL.NewEpochState era)
  , shelleyLedgerTransition :: !ShelleyTransition
  , shelleyLedgerTables :: !(LedgerTables (ShelleyBlock proto era) mk)
  }
  deriving Generic

deriving instance
  (ShelleyBasedEra era, EqMK mk) =>
  Eq (LedgerState (ShelleyBlock proto era) mk)
deriving instance
  (ShelleyBasedEra era, NoThunksMK mk) =>
  NoThunks (LedgerState (ShelleyBlock proto era) mk)
deriving instance
  (ShelleyBasedEra era, ShowMK mk) =>
  Show (LedgerState (ShelleyBlock proto era) mk)

-- | Information required to determine the hard fork point from Shelley to the
-- next ledger
newtype ShelleyTransition = ShelleyTransitionInfo
  { shelleyAfterVoting :: Word32
  -- ^ The number of blocks in this epoch past the voting deadline
  --
  -- We record this to make sure that we can tell the HFC about hard forks
  -- if and only if we are certain:
  --
  -- 1. Blocks that came in within an epoch after the 4k/f voting deadline
  --    are not relevant (10k/f - 2 * 3k/f).
  -- 2. Since there are slots between blocks, we are probably only sure that
  --    there will be no more relevant block when we have seen the first
  --    block after the deadline.
  -- 3. If we count how many blocks we have seen post deadline, and we have
  --    reached k of them, we know that that last pre-deadline block won't
  --    be rolled back anymore.
  -- 4. At this point we can look at the ledger state and see if there is
  --    a new protocol version update scheduled on the next epoch boundary,
  --    and notify the HFC that we need to transition into a new era at that
  --    point.
  }
  deriving stock (Eq, Show, Generic)
  deriving newtype NoThunks

shelleyLedgerTipPoint ::
  LedgerState (ShelleyBlock proto era) mk ->
  Point (ShelleyBlock proto era)
shelleyLedgerTipPoint = shelleyTipToPoint . shelleyLedgerTip

instance ShelleyCompatible proto era => UpdateLedger (ShelleyBlock proto era)

-- | The only purpose of this type is to modify the MemPack instance to use big
-- endian serialization. This is necessary to ensure streaming functions of the
-- UTxO set preserve the order of the entries, as otherwise we would get
-- different sortings if sorting via the Serialized form and the Haskell Ord
-- instance.
--
-- TODO: fix this in the Ledger. See cardano-ledger#5336.
newtype BigEndianTxIn = BigEndianTxIn {getOriginalTxIn :: SL.TxIn}
  deriving newtype (Eq, Show, Ord, NoThunks)

newtype BigEndianTxIx = BigEndianTxIx {getOriginalTxIx :: SL.TxIx}

instance MemPack BigEndianTxIx where
  typeName = "BigEndianTxIx"
  packedByteCount = packedByteCount . getOriginalTxIx
  packM (BigEndianTxIx (SL.TxIx w)) = packM (byteSwap16 w)
  unpackM = BigEndianTxIx . SL.TxIx . byteSwap16 <$> unpackM

instance MemPack BigEndianTxIn where
  typeName = "BigEndianTxIn"
  packedByteCount = packedByteCount . getOriginalTxIn
  packM (BigEndianTxIn (SL.TxIn txid txix)) = do
    packM txid
    packM (BigEndianTxIx txix)
  unpackM = do
    BigEndianTxIn <$> (SL.TxIn <$> unpackM <*> (getOriginalTxIx <$> unpackM))

type instance TxIn (ShelleyBlock proto era) = BigEndianTxIn
type instance TxOut (ShelleyBlock proto era) = Core.TxOut era

instance
  (txout ~ Core.TxOut era, MemPack txout) =>
  IndexedMemPack LedgerState (ShelleyBlock proto era) txout
  where
  indexedTypeName _ _ = typeName @txout
  indexedPackedByteCount _ = packedByteCount
  indexedPackM _ = packM
  indexedUnpackM _ = unpackM

instance
  ShelleyCompatible proto era =>
  SerializeTablesWithHint LedgerState (ShelleyBlock proto era)
  where
  encodeTablesWithHint _ (LedgerTables (ValuesMK tbs)) =
    toPlainEncoding (Core.eraProtVerLow @era) $ encodeMap encodeMemPack encodeMemPack tbs
  decodeTablesWithHint st =
    let certInterns =
          internsFromMap $
            shelleyLedgerState st
              ^. SL.nesEsL
                . SL.esLStateL
                . SL.lsCertStateL
                . SL.certDStateL
                . SL.accountsL
                . SL.accountsMapL
     in LedgerTables . ValuesMK <$> (eraDecoder @era $ decodeMap decodeMemPack (decShareCBOR certInterns))

instance
  ShelleyBasedEra era =>
  HasLedgerTables LedgerState (ShelleyBlock proto era)
  where
  projectLedgerTables = shelleyLedgerTables
  withLedgerTables st tables =
    ShelleyLedgerState
      { shelleyLedgerTip
      , shelleyLedgerState
      , shelleyLedgerTransition
      , shelleyLedgerTables = tables
      }
   where
    ShelleyLedgerState
      { shelleyLedgerTip
      , shelleyLedgerState
      , shelleyLedgerTransition
      } = st

instance
  ShelleyBasedEra era =>
  HasLedgerTables (Ticked LedgerState) (ShelleyBlock proto era)
  where
  projectLedgerTables = tickedShelleyLedgerTables
  withLedgerTables st tables =
    TickedShelleyLedgerState
      { untickedShelleyLedgerTip
      , tickedShelleyLedgerTransition
      , tickedShelleyLedgerState
      , tickedShelleyLedgerTables = tables
      }
   where
    TickedShelleyLedgerState
      { untickedShelleyLedgerTip
      , tickedShelleyLedgerTransition
      , tickedShelleyLedgerState
      } = st

instance
  ShelleyBasedEra era =>
  CanStowLedgerTables (LedgerState (ShelleyBlock proto era))
  where
  stowLedgerTables st =
    ShelleyLedgerState
      { shelleyLedgerTip = shelleyLedgerTip
      , shelleyLedgerState = shelleyLedgerState'
      , shelleyLedgerTransition = shelleyLedgerTransition
      , shelleyLedgerTables = emptyLedgerTables
      }
   where
    (_, shelleyLedgerState') = shelleyLedgerState `slUtxoL` SL.UTxO (coerceMapKeys m)
    ShelleyLedgerState
      { shelleyLedgerTip
      , shelleyLedgerState
      , shelleyLedgerTransition
      , shelleyLedgerTables = LedgerTables (ValuesMK m)
      } = st
  unstowLedgerTables st =
    ShelleyLedgerState
      { shelleyLedgerTip = shelleyLedgerTip
      , shelleyLedgerState = shelleyLedgerState'
      , shelleyLedgerTransition = shelleyLedgerTransition
      , shelleyLedgerTables = LedgerTables (ValuesMK (coerceMapKeys $ SL.unUTxO tbs))
      }
   where
    (tbs, shelleyLedgerState') = shelleyLedgerState `slUtxoL` mempty
    ShelleyLedgerState
      { shelleyLedgerTip
      , shelleyLedgerState
      , shelleyLedgerTransition
      } = st

instance
  ShelleyBasedEra era =>
  CanStowLedgerTables (Ticked LedgerState (ShelleyBlock proto era))
  where
  stowLedgerTables st =
    TickedShelleyLedgerState
      { untickedShelleyLedgerTip = untickedShelleyLedgerTip
      , tickedShelleyLedgerTransition = tickedShelleyLedgerTransition
      , tickedShelleyLedgerState = tickedShelleyLedgerState'
      , tickedShelleyLedgerTables = emptyLedgerTables
      }
   where
    (_, tickedShelleyLedgerState') =
      tickedShelleyLedgerState `slUtxoL` SL.UTxO (coerceMapKeys tbs)
    TickedShelleyLedgerState
      { untickedShelleyLedgerTip
      , tickedShelleyLedgerTransition
      , tickedShelleyLedgerState
      , tickedShelleyLedgerTables = LedgerTables (ValuesMK tbs)
      } = st

  unstowLedgerTables st =
    TickedShelleyLedgerState
      { untickedShelleyLedgerTip = untickedShelleyLedgerTip
      , tickedShelleyLedgerTransition = tickedShelleyLedgerTransition
      , tickedShelleyLedgerState = tickedShelleyLedgerState'
      , tickedShelleyLedgerTables = LedgerTables (ValuesMK (coerceMapKeys (SL.unUTxO tbs)))
      }
   where
    (tbs, tickedShelleyLedgerState') = tickedShelleyLedgerState `slUtxoL` mempty
    TickedShelleyLedgerState
      { untickedShelleyLedgerTip
      , tickedShelleyLedgerTransition
      , tickedShelleyLedgerState
      } = st

slUtxoL :: SL.NewEpochState era -> SL.UTxO era -> (SL.UTxO era, SL.NewEpochState era)
slUtxoL st vals =
  st
    & SL.nesEsL
      . SL.esLStateL
      . SL.lsUTxOStateL
      . SL.utxoL
      <<.~ vals

{-------------------------------------------------------------------------------
  GetTip
-------------------------------------------------------------------------------}

instance GetTip (LedgerState (ShelleyBlock proto era)) where
  getTip = castPoint . shelleyLedgerTipPoint

instance GetTip (Ticked LedgerState (ShelleyBlock proto era)) where
  getTip = castPoint . untickedShelleyLedgerTipPoint

{-------------------------------------------------------------------------------
  Ticking
-------------------------------------------------------------------------------}

-- | Ticking only affects the state itself
data instance Ticked LedgerState (ShelleyBlock proto era) mk = TickedShelleyLedgerState
  { untickedShelleyLedgerTip :: !(WithOrigin (ShelleyTip proto era))
  , tickedShelleyLedgerTransition :: !ShelleyTransition
  -- ^ We are counting blocks within an epoch, this means:
  --
  -- 1. We are only incrementing this when /applying/ a block, not when ticking.
  -- 2. However, we count within an epoch, which is slot-based. So the count
  --    must be reset when /ticking/, not when applying a block.
  , tickedShelleyLedgerState :: !(SL.NewEpochState era)
  , tickedShelleyLedgerTables :: !(LedgerTables (ShelleyBlock proto era) mk)
  }
  deriving Generic

untickedShelleyLedgerTipPoint ::
  TickedLedgerState (ShelleyBlock proto era) mk ->
  Point (ShelleyBlock proto era)
untickedShelleyLedgerTipPoint = shelleyTipToPoint . untickedShelleyLedgerTip

type instance AuxLedgerEvent (ShelleyBlock proto era) = ShelleyLedgerEvent era

instance ShelleyBasedEra era => IsLedger LedgerState (ShelleyBlock proto era) where
  type LedgerErr LedgerState (ShelleyBlock proto era) = SL.BlockTransitionError era

  applyChainTickLedgerResult
    evs
    cfg
    slotNo
    ShelleyLedgerState
      { shelleyLedgerTip
      , shelleyLedgerState
      , shelleyLedgerTransition
      } =
      appTick globals shelleyLedgerState slotNo <&> \l' ->
        TickedShelleyLedgerState
          { untickedShelleyLedgerTip = shelleyLedgerTip
          , tickedShelleyLedgerTransition =
              -- The voting resets each epoch
              if isNewEpoch ei (shelleyTipSlotNo <$> shelleyLedgerTip) slotNo
                then
                  ShelleyTransitionInfo{shelleyAfterVoting = 0}
                else
                  shelleyLedgerTransition
          , tickedShelleyLedgerState = l'
          , -- The UTxO set is only mutated by block/transaction execution and
            -- era translations, that is why we put empty tables here.
            tickedShelleyLedgerTables = emptyLedgerTables
          }
     where
      globals = shelleyLedgerGlobals cfg

      ei :: EpochInfo Identity
      ei = SL.epochInfoPure globals

      appTick =
        uncurry (flip LedgerResult) ..: case evs of
          ComputeLedgerEvents ->
            second (map ShelleyLedgerEventTICK)
              ..: SL.applyTick STS.EPReturn
          OmitLedgerEvents ->
            (,[]) ..: SL.applyTickNoEvents

-- | All events emitted by the Shelley ledger API
data ShelleyLedgerEvent era
  = -- | An event emitted when (re)applying a block
    ShelleyLedgerEventBBODY (STS.Event (Core.EraRule "BBODY" era))
  | -- | An event emitted during the chain tick
    ShelleyLedgerEventTICK (STS.Event (Core.EraRule "TICK" era))
  | -- | An event emitted when applying an endorser block. Only an era with
    -- endorser blocks emits it.
    ShelleyLedgerEventEB (STS.Event (Core.EraRule "EB" era))

instance
  ShelleyCompatible proto era =>
  ApplyBlock LedgerState (ShelleyBlock proto era)
  where
  -- Note: in the Shelley ledger, the @CHAIN@ rule is used to apply a whole
  -- block. In consensus, we split up the application of a block to the ledger
  -- into separate steps that are performed together by 'applyExtLedgerState':
  --
  -- + 'applyChainTickLedgerResult': executes the @TICK@ transition
  -- + 'validateHeader':
  --    - 'validateEnvelope': executes the @chainChecks@
  --    - 'updateChainDepState': executes the @PRTCL@ transition
  -- + 'applyBlockLedgerResult': executes the @BBODY@ transition
  --
  applyBlockLedgerResultWithValidation doValidate evs cfg blk st =
    liftEither $ checkLeiosCertEbApplied blk st *> applyHelper appBlk cfg blk st
   where
    -- Apply the BBODY transition using the ticked state
    appBlk =
      fmap (uncurry (flip LedgerResult)) ..: case evs of
        ComputeLedgerEvents ->
          fmap (second (map ShelleyLedgerEventBBODY))
            ..: SL.applyBlockEither STS.EPReturn doValidate
        OmitLedgerEvents ->
          fmap (,[])
            ..: SL.applyBlockEitherNoEvents doValidate

  applyBlockLedgerResult = defaultApplyBlockLedgerResult

  reapplyBlockLedgerResult =
    defaultReapplyBlockLedgerResult (\err -> Exception.throw $! ShelleyReapplyException @era err)

instance
  ShelleyCompatible proto era =>
  GetBlockKeySets (ShelleyBlock proto era)
  where
  getBlockKeySets =
    LedgerTables
      . KeysMK
      . coerceSet
      . Core.neededTxInsForBlock
      . shelleyBlockRaw

{-------------------------------------------------------------------------------
  Leios
-------------------------------------------------------------------------------}

instance ShelleyCompatible proto era => BlockSupportsLeios (ShelleyBlock proto era) where
  blockLeiosCert ShelleyBlock{shelleyBlockRaw = SL.Block _ blockBody} =
    SL.strictMaybeToMaybe (bodyLeiosCert blockBody)

  ledgerAnnouncedLeiosPoint st =
    toPoint
      <$> SL.strictMaybeToMaybe
        (shelleyLedgerState st ^. SL.nesEsL . SL.esLStateL . SL.lsLastEbAnnouncementL)
   where
    toPoint SL.EbAnnouncement{SL.ebAnnouncement = ann, SL.ebAnnouncementSlotNo = slot} =
      MkLeiosPoint slot (extractHash (Core.ebReferencesAnnouncementHash ann))

  -- Only an era with a 'LeiosEraDict' has endorser blocks.
  applyEndorserBlock evs cfg readTables serialised st =
    case getLeiosEraDict (Proxy @era) of
      Nothing -> pure $ Left NotSupportedApplyEndorserBlock
      Just dict -> applyEraEndorserBlock dict evs cfg readTables serialised st

  -- Only an era with a 'LeiosEraDict' has endorser blocks.
  inlineEndorserBlockTxs serialised blk =
    case getLeiosEraDict (Proxy @era) of
      Nothing -> Left $ DecoderErrorCustom "EndorserBlock" "an era without Leios"
      Just dict -> inlineEraEndorserBlockTxs dict serialised blk

-- | 'inlineEndorserBlockTxs' in an era with endorser blocks.
inlineEraEndorserBlockTxs ::
  forall proto era.
  ShelleyCompatible proto era =>
  LeiosEraDict era ->
  SerialisedEndorserBlock ->
  ShelleyBlock proto era ->
  Either DecoderError (ShelleyBlock proto era)
inlineEraEndorserBlockTxs dict@LeiosEraDict (MkSerialisedEndorserBlock _ txsBytes) blk = do
  txs <- decodeEbTxs dict txsBytes
  pure
    blk
      { shelleyBlockRaw =
          SL.Block hdr (body & Core.txSeqBlockBodyL .~ StrictSeq.fromList txs)
      }
 where
  SL.Block hdr body = shelleyBlockRaw blk

-- | Decode the transactions of an endorser block, in an era with endorser
-- blocks.
decodeEbTxs ::
  forall era.
  Era era =>
  LeiosEraDict era ->
  [LeiosTx] ->
  Either DecoderError [Core.Tx Core.TopTx era]
decodeEbTxs LeiosEraDict = traverse $ \(MkLeiosTx bytes) ->
  decodeFullAnnotator (Core.eraProtVerLow @era) "Tx" decCBOR (Lazy.fromStrict bytes)

-- | 'applyEndorserBlock' in an era with endorser blocks.
applyEraEndorserBlock ::
  forall m proto era.
  (Monad m, ShelleyCompatible proto era) =>
  LeiosEraDict era ->
  ComputeLedgerEvents ->
  LedgerConfig (ShelleyBlock proto era) ->
  ReadLedgerTables m (ShelleyBlock proto era) ->
  SerialisedEndorserBlock ->
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  m
    ( Either
        ApplyEndorserBlockError
        (LedgerResult (ShelleyBlock proto era) (LedgerState (ShelleyBlock proto era) DiffMK))
    )
applyEraEndorserBlock dict@LeiosEraDict evs cfg readTables serialised st =
  case goDecode serialised of
    Left err -> pure . Left $ UndecodableEndorserBlock err
    Right eb -> do
      values <- readTables $ keys eb
      pure . Right $ apply eb values
 where
  goDecode (MkSerialisedEndorserBlock (Serialised ebBytes) txsBytes) = do
    references <- decodeFullAnnotator (Core.eraProtVerLow @era) "EndorserBlock" decCBOR ebBytes
    txs <- decodeEbTxs dict txsBytes
    pure $
      mkBasicEndorserBlock
        & referencesEndorserBlockL .~ references
        & transactionsEndorserBlockL .~ EbTransactions (StrictSeq.fromList txs)

  -- Like 'Core.neededTxInsForBlock': only the inputs the endorser block does
  -- not produce itself.
  keys eb =
    LedgerTables . KeysMK . coerceSet $
      Set.filter (\(SL.TxIn txId _) -> txId `Set.notMember` ownTxIds) allTxIns
   where
    txs = unEbTransactions (eb ^. transactionsEndorserBlockL)
    allTxIns = foldMap (^. Core.bodyTxL . Core.allInputsTxBodyF) txs
    ownTxIds = foldMap (Set.singleton . Core.txIdTx) txs

  apply eb values =
    let before = st `withLedgerTables` values
        stowed = stowLedgerTables before
        (newEpochState, events) = applyLedger (shelleyLedgerState stowed) eb
        after = stowed{shelleyLedgerState = newEpochState}
     in LedgerResult
          { lrEvents = map ShelleyLedgerEventEB events
          , lrResult = trackingToDiffs $ calculateDifference before $ unstowLedgerTables after
          }

  -- Without events, call the ledger's 'applyEndorserBlockNoValidation'.
  -- That function throws its events away, so with events, do the same work
  -- here: apply the transactions without validating them, keep the events,
  -- and check the references.
  applyLedger nes eb = case evs of
    OmitLedgerEvents ->
      ( applyEndorserBlockNoValidation @(LeiosLedger.Header StandardCrypto)
          (shelleyLedgerGlobals cfg)
          nes
          eb
      , []
      )
    ComputeLedgerEvents ->
      let (nes', _failures, events) =
            Dijkstra.applyEndorserBlock @(LeiosLedger.Header StandardCrypto)
              STS.EPReturn
              STS.ValidateNone
              (shelleyLedgerGlobals cfg)
              nes
              eb
       in case invalidReferences nes eb of
            Nothing -> (nes', events)
            Just failures -> Exception.throw $ InvalidEndorserBlockReferences failures callStack

  -- The checks of the ledger's 'applyEndorserBlockNoValidation', copied from it,
  -- which the @EB@ rule skips without validation. Keep them in step with it.
  invalidReferences nes eb =
    let refs = eb ^. referencesEndorserBlockL
     in case SL.strictMaybeToMaybe (nes ^. SL.nesEsL . SL.esLStateL . SL.lsLastEbAnnouncementL) of
          Nothing ->
            Just $
              Dijkstra.EbWasNotAnnouncedInEB (Dijkstra.EbWasNotAnnounced $ Core.hashAnnotated refs) NE.:| []
          Just announcement ->
            -- The failures, if any. This is 'failureToMaybe' from
            -- validation-selective, which this package does not depend on.
            bifoldMap Just (const Nothing) $
              Dijkstra.validateEbReferences
                (nes ^. SL.nesEsL . SL.curPParamsEpochStateL)
                announcement
                refs

data ShelleyReapplyException
  = forall era.
    Show (SL.BlockTransitionError era) =>
    ShelleyReapplyException (SL.BlockTransitionError era)

instance Show ShelleyReapplyException where
  show (ShelleyReapplyException err) = "(ShelleyReapplyException " <> show err <> ")"

instance Exception.Exception ShelleyReapplyException

-- | Reject a block with a Leios certificate on a state that has not applied
-- the endorser block it certifies. The ledger checks this as a BBODY
-- predicate, which reapplication skips, so a caller that left out the
-- endorser block would otherwise get a state without it.
checkLeiosCertEbApplied ::
  forall proto era mk.
  ShelleyCompatible proto era =>
  ShelleyBlock proto era ->
  Ticked LedgerState (ShelleyBlock proto era) mk ->
  Either (SL.BlockTransitionError era) ()
checkLeiosCertEbApplied blk st =
  case (getLeiosEraDict (Proxy @era), blockLeiosCert blk) of
    (Just LeiosEraDict, Just _) ->
      case SL.strictMaybeToMaybe
        (tickedShelleyLedgerState st ^. SL.nesEsL . SL.esLStateL . SL.lsLastEbAnnouncementL) of
        Nothing ->
          Left $ SL.BlockTransitionError $ Core.injectFailure Dijkstra.LeiosCertWithoutEbAnnouncement NE.:| []
        Just SL.EbAnnouncement{SL.ebIsApplied}
          | ebIsApplied -> Right ()
          | otherwise ->
              Left $ SL.BlockTransitionError $ Core.injectFailure Dijkstra.LeiosCertEbNotApplied NE.:| []
    _ -> Right ()

applyHelper ::
  forall proto era.
  ShelleyCompatible proto era =>
  ( SL.Globals ->
    SL.NewEpochState era ->
    SL.Block (ShelleyProtocolHeader proto) era ->
    Either
      (SL.BlockTransitionError era)
      ( LedgerResult
          (ShelleyBlock proto era)
          (SL.NewEpochState era)
      )
  ) ->
  LedgerConfig (ShelleyBlock proto era) ->
  ShelleyBlock proto era ->
  Ticked LedgerState (ShelleyBlock proto era) ValuesMK ->
  Either
    (SL.BlockTransitionError era)
    ( LedgerResult
        (ShelleyBlock proto era)
        (LedgerState (ShelleyBlock proto era) DiffMK)
    )
applyHelper f cfg blk stBefore = do
  let TickedShelleyLedgerState
        { tickedShelleyLedgerTransition
        , tickedShelleyLedgerState
        } = stowLedgerTables stBefore

  ledgerResult <-
    f
      globals
      tickedShelleyLedgerState
      (shelleyBlockRaw blk)

  let track ::
        LedgerState (ShelleyBlock proto era) ValuesMK ->
        LedgerState (ShelleyBlock proto era) TrackingMK
      track = calculateDifference stBefore

  return $
    ledgerResult <&> \newNewEpochState ->
      trackingToDiffs $
        track $
          unstowLedgerTables $
            ShelleyLedgerState
              { shelleyLedgerTip =
                  NotOrigin
                    ShelleyTip
                      { shelleyTipBlockNo = blockNo blk
                      , shelleyTipSlotNo = blockSlot blk
                      , shelleyTipHash = blockHash blk
                      }
              , shelleyLedgerState =
                  newNewEpochState
              , shelleyLedgerTransition =
                  ShelleyTransitionInfo
                    { shelleyAfterVoting =
                        -- We count the number of blocks that have been applied after the
                        -- voting deadline has passed.
                        (if blockSlot blk >= votingDeadline then succ else id) $
                          shelleyAfterVoting tickedShelleyLedgerTransition
                    }
              , shelleyLedgerTables = emptyLedgerTables
              }
 where
  globals = shelleyLedgerGlobals cfg
  swindow = SL.stabilityWindow globals

  ei :: EpochInfo Identity
  ei = SL.epochInfoPure globals

  -- The start of the next epoch is within the safe zone, always.
  startOfNextEpoch :: SlotNo
  startOfNextEpoch = runIdentity $ do
    blockEpoch <- epochInfoEpoch ei (blockSlot blk)
    let nextEpoch = succ blockEpoch
    epochInfoFirst ei nextEpoch

  -- The block must come in strictly before the voting deadline
  -- See Fig 13, "Protocol Parameter Update Inference Rules", of the
  -- Shelley specification.
  votingDeadline :: SlotNo
  votingDeadline = subSlots (2 * swindow) startOfNextEpoch

instance ShelleyBasedEra era => HasHardForkHistory (ShelleyBlock proto era) where
  type HardForkIndices (ShelleyBlock proto era) = '[ShelleyBlock proto era]
  hardForkSummary =
    neverForksHardForkSummary $ \cfg ->
      shelleyEraParamsNeverHardForks
        (shelleyLedgerGenesis cfg)
        (getShelleyEraPerasRoundLength (Proxy @era))

instance
  ShelleyCompatible proto era =>
  CommonProtocolParams (ShelleyBlock proto era)
  where
  maxHeaderSize = fromIntegral . view ppMaxBHSizeL . getPParams . shelleyLedgerState
  maxTxSize = view ppMaxTxSizeL . getPParams . shelleyLedgerState

{-------------------------------------------------------------------------------
  ValidateEnvelope
-------------------------------------------------------------------------------}

instance ShelleyCompatible proto era => BasicEnvelopeValidation (ShelleyBlock proto era)

-- defaults all OK

instance ShelleyCompatible proto era => ValidateEnvelope (ShelleyBlock proto era) where
  type
    OtherHeaderEnvelopeError (ShelleyBlock proto era) =
      EnvelopeCheckError proto

  additionalEnvelopeChecks cfg lv hdr =
    envelopeChecks (configConsensus cfg) lv (shelleyHeaderRaw hdr)

{-------------------------------------------------------------------------------
  Auxiliary
-------------------------------------------------------------------------------}

getPParams :: SL.EraGov era => SL.NewEpochState era -> Core.PParams era
getPParams = view $ SL.newEpochStateGovStateL . SL.curPParamsGovStateL

{-------------------------------------------------------------------------------
  Serialisation
-------------------------------------------------------------------------------}

encodeShelleyAnnTip :: AnnTip (ShelleyBlock proto era) -> Encoding
encodeShelleyAnnTip = defaultEncodeAnnTip toCBOR

decodeShelleyAnnTip :: Decoder s (AnnTip (ShelleyBlock proto era))
decodeShelleyAnnTip = defaultDecodeAnnTip fromCBOR

encodeShelleyHeaderState ::
  ShelleyCompatible proto era =>
  HeaderState (ShelleyBlock proto era) ->
  Encoding
encodeShelleyHeaderState =
  encodeHeaderState
    encode
    encodeShelleyAnnTip

encodeShelleyTip :: ShelleyTip proto era -> Encoding
encodeShelleyTip
  ShelleyTip
    { shelleyTipSlotNo
    , shelleyTipBlockNo
    , shelleyTipHash
    } =
    mconcat
      [ CBOR.encodeListLen 3
      , encode shelleyTipSlotNo
      , encode shelleyTipBlockNo
      , encode shelleyTipHash
      ]

decodeShelleyTip :: Decoder s (ShelleyTip proto era)
decodeShelleyTip = do
  enforceSize "ShelleyTip" 3
  shelleyTipSlotNo <- decode
  shelleyTipBlockNo <- decode
  shelleyTipHash <- decode
  return
    ShelleyTip
      { shelleyTipSlotNo
      , shelleyTipBlockNo
      , shelleyTipHash
      }

encodeShelleyTransition :: ShelleyTransition -> Encoding
encodeShelleyTransition ShelleyTransitionInfo{shelleyAfterVoting} =
  mconcat
    [ CBOR.encodeWord32 shelleyAfterVoting
    ]

decodeShelleyTransition :: Decoder s ShelleyTransition
decodeShelleyTransition = do
  shelleyAfterVoting <- CBOR.decodeWord32
  return ShelleyTransitionInfo{shelleyAfterVoting}

encodeShelleyLedgerState ::
  ShelleyCompatible proto era =>
  LedgerState (ShelleyBlock proto era) EmptyMK ->
  Encoding
encodeShelleyLedgerState
  ShelleyLedgerState
    { shelleyLedgerTip
    , shelleyLedgerState
    , shelleyLedgerTransition
    } =
    mconcat $
      [ CBOR.encodeListLen 3
      , encodeWithOrigin encodeShelleyTip shelleyLedgerTip
      , toCBOR shelleyLedgerState
      , encodeShelleyTransition shelleyLedgerTransition
      ]

decodeShelleyLedgerState ::
  forall era proto s.
  ShelleyCompatible proto era =>
  Decoder s (LedgerState (ShelleyBlock proto era) EmptyMK)
decodeShelleyLedgerState = do
  enforceSize "ShelleyLedgerState" 3
  shelleyLedgerTip <- decodeWithOrigin decodeShelleyTip
  shelleyLedgerState <- fromCBOR
  shelleyLedgerTransition <- decodeShelleyTransition
  return
    ShelleyLedgerState
      { shelleyLedgerTip
      , shelleyLedgerState
      , shelleyLedgerTransition
      , shelleyLedgerTables = emptyLedgerTables
      }

instance CanUpgradeLedgerTables LedgerState (ShelleyBlock proto era) where
  upgradeTables _ _ = id

{-------------------------------------------------------------------------------
  LedgerSupportsPeras
-------------------------------------------------------------------------------}

instance LedgerStateSupportsPeras (LedgerState (ShelleyBlock proto era)) where
  getPoolDistr =
    view SL.nesStakePoolDistrG . shelleyLedgerState

instance LedgerStateSupportsPeras (Ticked LedgerState (ShelleyBlock proto era)) where
  getPoolDistr =
    view SL.nesStakePoolDistrG . tickedShelleyLedgerState
