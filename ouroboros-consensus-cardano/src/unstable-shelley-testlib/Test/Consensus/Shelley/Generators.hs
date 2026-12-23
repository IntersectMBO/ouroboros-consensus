{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Consensus.Shelley.Generators (SomeResult (..)) where

import qualified Cardano.Crypto.KES as KES
import Cardano.Crypto.Util (SignableRepresentation)
import Cardano.Ledger.BaseTypes (ProtVer (..), StrictMaybe (..), getVersion, isSJust)
import Cardano.Ledger.Block (BlockHeaderVersionInfo (..))
import Cardano.Ledger.Core (TranslationContext)
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Dijkstra.BlockBody (DijkstraEraBlockBody, leiosCertBlockBodyL)
import qualified Cardano.Ledger.Shelley.API as SL
import Cardano.Ledger.State (InstantStake)
import Cardano.Protocol.Crypto (Crypto (KES))
import qualified Cardano.Protocol.Leios.BlockHeader as Leios
import qualified Cardano.Protocol.Praos.BlockHeader as Praos
import qualified Cardano.Protocol.TPraos.API as SL
import qualified Cardano.Protocol.TPraos.BlockHeader as SL
import Cardano.Protocol.TPraos.OCert (KESPeriod (..))
import Cardano.Slotting.EpochInfo
import Control.Monad (replicateM)
import qualified Data.ByteString.Short as SBS
import Data.Coerce (coerce)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Ratio ((%))
import qualified Data.Sequence.Strict as StrictSeq
import Data.Word (Word16, Word32)
import Lens.Micro ((&), (.~), (^.))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.HeaderValidation
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Query
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Protocol.Praos (Praos)
import qualified Ouroboros.Consensus.Protocol.Praos as Praos
import Ouroboros.Consensus.Protocol.Praos2 (Praos2)
import Ouroboros.Consensus.Protocol.TPraos (TPraos, TPraosState (..))
import Ouroboros.Consensus.Shelley.Eras
import Ouroboros.Consensus.Shelley.Ledger
import Ouroboros.Consensus.Shelley.Node.Common ()
import Ouroboros.Consensus.Shelley.Protocol.Praos ()
import Ouroboros.Consensus.Shelley.Protocol.TPraos ()
import Ouroboros.Network.Block (mkSerialised)
import Ouroboros.Network.Magic (NetworkMagic (..))
import Ouroboros.Network.PeerSelection.LedgerPeers.Type
  ( AccPoolStake (..)
  , LedgerPeerSnapshot (..)
  , LedgerPeersKind (..)
  , PoolStake (..)
  , RawBlockHash (..)
  , SingLedgerPeersKind (..)
  )
import Ouroboros.Network.PeerSelection.RelayAccessPoint
  ( IP (..)
  , LedgerRelayAccessPoint (..)
  )
import Test.Cardano.Ledger.Api.Arbitrary ()
import Test.Cardano.Ledger.Shelley.Constants
  ( defaultConstants
  , numCoreNodes
  )
import Test.Cardano.Ledger.Shelley.Generator.Presets (genIssuerKeys)
import Test.Cardano.Ledger.Shelley.Generator.ShelleyEraGen ()
import Test.Cardano.Ledger.Shelley.Serialisation.Generators ()
import Test.Cardano.Protocol.TPraos.Arbitrary (genBHeader)
import Test.Cardano.Protocol.TPraos.Create (AllIssuerKeys, mkBlock, mkOCert)
import Test.Consensus.Protocol.Serialisation.Generators ()
import Test.Consensus.Shelley.MockCrypto (CanMock)
import Test.QuickCheck hiding (Result)
import Test.Util.Orphans.Arbitrary ()
import Test.Util.Serialisation.Roundtrip
  ( Coherent (..)
  , WithVersion (..)
  )
import Test.Util.Serialisation.SomeResult (SomeResult (..))

{-------------------------------------------------------------------------------
  Generators

  These are generators for roundtrip tests, so the generated values are not
  necessarily valid
-------------------------------------------------------------------------------}

-- | The upstream 'Arbitrary' instance for Shelley blocks does not generate
-- coherent blocks, so neither does this.
instance
  CanMock (TPraos crypto) era =>
  Arbitrary (ShelleyBlock (TPraos crypto) era)
  where
  arbitrary = do
    allPoolKeys <-
      replicateM (fromIntegral $ numCoreNodes defaultConstants) $
        genIssuerKeys defaultConstants
    mkShelleyBlock <$> (SL.Block <$> genBHeader allPoolKeys <*> genBlockBodyWithinLimits)

instance
  (Praos.PraosCrypto crypto, CanMock (Praos crypto) era) =>
  Arbitrary (ShelleyBlock (Praos crypto) era)
  where
  arbitrary = mkShelleyBlock <$> blk
   where
    blk = SL.Block <$> arbitrary <*> genBlockBodyWithinLimits

instance
  (Praos.PraosCrypto crypto, CanMock (Praos2 crypto) era) =>
  Arbitrary (ShelleyBlock (Praos2 crypto) era)
  where
  arbitrary = mkShelleyBlock <$> blk
   where
    blk = SL.Block <$> arbitrary <*> genBlockBodyWithinLimits

-- | This uses a different upstream generator to ensure the header and block
-- body relate as expected.
instance
  CanMock (TPraos crypto) era =>
  Arbitrary (Coherent (ShelleyBlock (TPraos crypto) era))
  where
  arbitrary = do
    allPoolKeys <-
      replicateM (fromIntegral $ numCoreNodes defaultConstants) $
        genIssuerKeys defaultConstants
    Coherent . mkShelleyBlock <$> genCoherentBlockWithinLimits allPoolKeys

-- | Create a coherent Praos block
--
--   TODO Establish a coherent block without doing this translation from a
--   TPraos header.
instance
  CanMock (Praos crypto) era =>
  Arbitrary (Coherent (ShelleyBlock (Praos crypto) era))
  where
  arbitrary = do
    allPoolKeys <-
      replicateM (fromIntegral $ numCoreNodes defaultConstants) $
        genIssuerKeys defaultConstants
    blk <- genCoherentBlockWithinLimits allPoolKeys
    Coherent . mkBlk <$> pure blk
   where
    mkBlk sleBlock =
      mkShelleyBlock $
        let
          SL.Block hdr1 bdy = sleBlock
         in
          SL.Block (translateHeader hdr1) bdy

    translateHeader :: Crypto c => SL.BHeader c -> Praos.Header c
    translateHeader (SL.BHeader bhBody bhSig) =
      Praos.Header hBody hSig
     where
      hBody =
        Praos.HeaderBody
          { Praos.hbBlockNo = SL.bheaderBlockNo bhBody
          , Praos.hbSlotNo = SL.bheaderSlotNo bhBody
          , Praos.hbPrev = SL.bheaderPrev bhBody
          , Praos.hbVk = SL.bheaderVk bhBody
          , Praos.hbVrfVk = SL.bheaderVrfVk bhBody
          , Praos.hbVrfRes = coerce $ SL.bheaderEta bhBody
          , Praos.hbBodySize = SL.bsize bhBody
          , Praos.hbBodyHash = SL.bhash bhBody
          , Praos.hbOCert = SL.bheaderOCert bhBody
          , Praos.hbProtVer = SL.bprotver bhBody
          }
      hSig = coerce bhSig

-- | The constitutional guardrails limit a block body to 122,880 bytes (MBBS-01)
-- and a transaction to 32,768 bytes (MTS-01).
maxBlockBodySize, maxTxSize :: Word32
maxBlockBodySize = 122_880
maxTxSize = 32_768

-- | Up to as many transactions as the size, as long as they fit a block body.
-- The upstream transaction generators grow much faster than the size, so each
-- transaction is generated at a fifth of it, and again at half that while it
-- exceeds 'maxTxSize'.
genTxsWithinLimits ::
  (Core.EraTx era, Arbitrary (Core.Tx Core.TopTx era)) => Gen [Core.Tx Core.TopTx era]
genTxsWithinLimits = sized $ \n -> choose (0, n) >>= go 0
 where
  go _ 0 = pure []
  go size k = do
    tx <- genTx
    let size' = size + tx ^. Core.sizeTxF
    if size' > maxBlockBodySize
      then pure []
      else (tx :) <$> go size' (k - 1)

  genTx = scale (`div` 5) genTxWithinLimit

  genTxWithinLimit = do
    tx <- arbitrary
    if tx ^. Core.sizeTxF <= maxTxSize
      then pure tx
      else scale (`div` 2) genTxWithinLimit

-- | A block body with 'genTxsWithinLimits', its other fields generated at size
-- zero.
genBlockBodyWithinLimits ::
  (Core.EraBlockBody era, Arbitrary (Core.BlockBody era), Arbitrary (Core.Tx Core.TopTx era)) =>
  Gen (Core.BlockBody era)
genBlockBodyWithinLimits = do
  body <- resize 0 arbitrary
  txs <- genTxsWithinLimits
  pure $ body & Core.txSeqBlockBodyL .~ StrictSeq.fromList txs

-- | The upstream 'Test.Cardano.Protocol.TPraos.Arbitrary.genCoherentBlock',
-- with 'genTxsWithinLimits'.
genCoherentBlockWithinLimits ::
  ( Core.EraBlockBody era
  , Arbitrary (Core.Tx Core.TopTx era)
  , KES.Signable (KES c) ~ SignableRepresentation
  , SL.PraosCrypto c
  ) =>
  [AllIssuerKeys c r] ->
  Gen (SL.Block (SL.BHeader c) era)
genCoherentBlockWithinLimits aiks = do
  prevHash <- arbitrary
  allPoolKeys <- elements aiks
  txs <- genTxsWithinLimits
  slot <- SlotNo <$> choose (0, 10)
  block <- BlockNo <$> choose (0, 100)
  epochNonce <- arbitrary
  pure $
    mkBlock prevHash allPoolKeys txs slot block epochNonce 1 1 $
      mkOCert allPoolKeys 1 (KESPeriod 1)

instance
  CanMock (TPraos crypto) era =>
  Arbitrary (Header (ShelleyBlock (TPraos crypto) era))
  where
  arbitrary = getHeader <$> arbitrary

instance
  CanMock (Praos crypto) era =>
  Arbitrary (Header (ShelleyBlock (Praos crypto) era))
  where
  arbitrary = do
    hdr <- arbitrary
    pure $ ShelleyHeader hdr (ShelleyHash $ Praos.headerHash hdr)

-- | Create a coherent Praos2 block, translating the header from TPraos as for
-- Praos.
instance
  (CanMock (Praos2 crypto) era, DijkstraEraBlockBody era) =>
  Arbitrary (Coherent (ShelleyBlock (Praos2 crypto) era))
  where
  arbitrary = do
    allPoolKeys <-
      replicateM (fromIntegral $ numCoreNodes defaultConstants) $
        genIssuerKeys defaultConstants
    SL.Block hdr bdy <- genCoherentBlockWithinLimits allPoolKeys
    pure $ Coherent $ mkShelleyBlock $ SL.Block (translateHeader bdy hdr) bdy
   where
    translateHeader bdy (SL.BHeader bhBody bhSig) =
      Leios.Header hBody (coerce bhSig)
     where
      hBody =
        Leios.mkHeaderBody (Proxy @era) $
          Leios.HeaderBodyRaw
            { Leios.hbrBlockNo = SL.bheaderBlockNo bhBody
            , Leios.hbrSlotNo = SL.bheaderSlotNo bhBody
            , Leios.hbrPrev = SL.bheaderPrev bhBody
            , Leios.hbrVk = SL.bheaderVk bhBody
            , Leios.hbrVrfVk = SL.bheaderVrfVk bhBody
            , Leios.hbrVrfRes = coerce $ SL.bheaderEta bhBody
            , Leios.hbrBodySize = SL.bsize bhBody
            , Leios.hbrBodyHash = SL.bhash bhBody
            , Leios.hbrOCert = SL.bheaderOCert bhBody
            , Leios.hbrVersionInfo =
                BlockHeaderVersionInfo
                  (getVersion $ pvMajor $ SL.bprotver bhBody)
                  (pvMinor $ SL.bprotver bhBody)
            , Leios.hbrBlockBodyContainsLeiosCert = isSJust $ bdy ^. leiosCertBlockBodyL
            , Leios.hbrEbReferencesAnnouncement = SNothing
            }

instance
  CanMock (Praos2 crypto) era =>
  Arbitrary (Header (ShelleyBlock (Praos2 crypto) era))
  where
  arbitrary = do
    hdr <- arbitrary
    pure $ ShelleyHeader hdr (ShelleyHash $ Leios.headerHash hdr)

instance Arbitrary ShelleyHash where
  arbitrary = ShelleyHash <$> arbitrary

instance CanMock proto era => Arbitrary (GenTx (ShelleyBlock proto era)) where
  arbitrary = mkShelleyTx <$> arbitrary

instance CanMock proto era => Arbitrary (GenTxId (ShelleyBlock proto era)) where
  arbitrary = ShelleyTxId <$> arbitrary

instance CanMock proto era => Arbitrary (SomeBlockQuery (BlockQuery (ShelleyBlock proto era))) where
  arbitrary =
    oneof
      [ pure $ SomeBlockQuery GetLedgerTip
      , pure $ SomeBlockQuery GetEpochNo
      , SomeBlockQuery . GetNonMyopicMemberRewards <$> arbitrary
      , pure $ SomeBlockQuery GetCurrentPParams
      , pure $ SomeBlockQuery DebugEpochState
      , (\(SomeBlockQuery q) -> SomeBlockQuery (GetCBOR q)) <$> arbitrary
      , SomeBlockQuery . GetFilteredDelegationsAndRewardAccounts <$> arbitrary
      , pure $ SomeBlockQuery GetGenesisConfig
      , pure $ SomeBlockQuery DebugNewEpochState
      , pure $ SomeBlockQuery GetStakeDistribution2
      , pure $ SomeBlockQuery (GetLedgerPeerSnapshot SingBigLedgerPeers)
      , pure $ SomeBlockQuery (GetLedgerPeerSnapshot SingAllLedgerPeers)
      ]

instance (Arbitrary (InstantStake era), CanMock proto era) => Arbitrary (SomeResult (ShelleyBlock proto era)) where
  arbitrary =
    oneof
      [ SomeResult GetLedgerTip <$> arbitrary
      , SomeResult GetEpochNo <$> arbitrary
      , SomeResult <$> (GetNonMyopicMemberRewards <$> arbitrary) <*> arbitrary
      , SomeResult GetCurrentPParams <$> arbitrary
      , SomeResult DebugEpochState <$> arbitrary
      , ( \(SomeResult q r) ->
            SomeResult (GetCBOR q) (mkSerialised (encodeShelleyResult maxBound q) r)
        )
          <$> arbitrary
      , SomeResult <$> (GetFilteredDelegationsAndRewardAccounts <$> arbitrary) <*> arbitrary
      , SomeResult GetGenesisConfig . compactGenesis <$> arbitrary
      , SomeResult DebugNewEpochState <$> arbitrary
      , SomeResult GetStakeDistribution2 <$> arbitrary
      , SomeResult (GetLedgerPeerSnapshot SingBigLedgerPeers) <$> genBigLedgerPeerSnapshot
      , SomeResult (GetLedgerPeerSnapshot SingAllLedgerPeers) <$> genAllLedgerPeerSnapshot
      ]

{-------------------------------------------------------------------------------
  Generators for ledger peer snapshots

  Plain 'Gen's rather than 'Arbitrary' instances, to avoid clashing with the
  orphan instances @ouroboros-network@'s test library defines for some of these
  types.
-------------------------------------------------------------------------------}

genBigLedgerPeerSnapshot :: Gen (LedgerPeerSnapshot BigLedgerPeers)
genBigLedgerPeerSnapshot =
  LedgerBigPeerSnapshotV23
    <$> genLedgerPeerSnapshotPoint
    <*> (NetworkMagic <$> arbitrary)
    <*> listOf
      ( (,)
          <$> (AccPoolStake <$> genStake)
          <*> ((,) <$> (PoolStake <$> genStake) <*> genRelays)
      )

genAllLedgerPeerSnapshot :: Gen (LedgerPeerSnapshot AllLedgerPeers)
genAllLedgerPeerSnapshot =
  LedgerAllPeerSnapshotV23
    <$> genLedgerPeerSnapshotPoint
    <*> (NetworkMagic <$> arbitrary)
    <*> listOf ((,) <$> (PoolStake <$> genStake) <*> genRelays)

-- | Both 'GenesisPoint' and 'BlockPoint' have their own encoding, so generate
-- both.
genLedgerPeerSnapshotPoint :: Gen (Point RawBlockHash)
genLedgerPeerSnapshotPoint =
  oneof
    [ pure GenesisPoint
    , BlockPoint
        <$> (SlotNo <$> arbitrary)
        <*> (RawBlockHash . SBS.pack <$> vectorOf 32 arbitrary)
    ]

-- | Stake is documented to be in @[0, 1]@.
genStake :: Gen Rational
genStake = (% 1000) <$> choose (0, 1000)

genRelays :: Gen (NonEmpty LedgerRelayAccessPoint)
genRelays =
  (:|)
    <$> genLedgerRelayAccessPoint
    <*> listOf genLedgerRelayAccessPoint

genLedgerRelayAccessPoint :: Gen LedgerRelayAccessPoint
genLedgerRelayAccessPoint =
  oneof
    [ LedgerRelayAccessAddress <$> genIP <*> genPort
    , LedgerRelayAccessDomain <$> genDomain <*> genPort
    , LedgerRelayAccessSRVDomain <$> genDomain
    ]
 where
  genIP = elements [IPv4 "1.1.1.1", IPv4 "3.3.3.3", IPv6 "2001:db8::1"]
  genDomain = elements ["test1.", "test2.", "test3."]
  genPort = fromIntegral <$> (arbitrary :: Gen Word16)

instance CanMock proto era => Arbitrary (Point (ShelleyBlock proto era)) where
  arbitrary = BlockPoint <$> arbitrary <*> arbitrary

instance Arbitrary TPraosState where
  arbitrary = do
    lastSlot <-
      frequency
        [ (1, return Origin)
        , (5, NotOrigin . SlotNo <$> choose (0, 100))
        ]
    TPraosState lastSlot <$> arbitrary

instance CanMock proto era => Arbitrary (ShelleyTip proto era) where
  arbitrary =
    ShelleyTip
      <$> arbitrary
      <*> arbitrary
      <*> arbitrary

instance Arbitrary ShelleyTransition where
  arbitrary = ShelleyTransitionInfo <$> arbitrary

instance
  (Arbitrary (InstantStake era), CanMock proto era) =>
  Arbitrary (LedgerState (ShelleyBlock proto era) EmptyMK)
  where
  arbitrary =
    ShelleyLedgerState
      <$> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> pure (LedgerTables EmptyMK)

instance
  (Arbitrary (InstantStake era), CanMock proto era) =>
  Arbitrary (LedgerState (ShelleyBlock proto era) ValuesMK)
  where
  arbitrary =
    ShelleyLedgerState
      <$> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> (LedgerTables . ValuesMK <$> arbitrary)

deriving newtype instance Arbitrary BigEndianTxIn

instance CanMock proto era => Arbitrary (AnnTip (ShelleyBlock proto era)) where
  arbitrary =
    AnnTip
      <$> arbitrary
      <*> (BlockNo <$> arbitrary)
      <*> arbitrary

instance Arbitrary ShelleyNodeToNodeVersion where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary ShelleyNodeToClientVersion where
  arbitrary = arbitraryBoundedEnum

instance
  ShelleyBasedEra era =>
  Arbitrary (SomeSecond (NestedCtxt f) (ShelleyBlock proto era))
  where
  arbitrary = return (SomeSecond indexIsTrivial)

{-------------------------------------------------------------------------------
  Generators for shelley ledger config
-------------------------------------------------------------------------------}

-- | Generate a 'ShelleyLedgerConfig' with a fixed 'EpochInfo' (see
-- 'arbitraryGlobalsWithFixedEpochInfo').
instance
  Arbitrary (TranslationContext era) =>
  Arbitrary (ShelleyLedgerConfig era)
  where
  arbitrary =
    ShelleyLedgerConfig
      <$> arbitrary
      <*> arbitraryGlobalsWithFixedEpochInfo
      <*> arbitrary

instance Arbitrary CompactGenesis where
  arbitrary = compactGenesis <$> arbitrary

-- | Generate 'Globals' with a fixed 'EpochInfo'. A fixed 'EpochInfo' is
-- comprehensive in the case of generating a 'ShelleyLedgerConfig' (see the
-- documentation for 'shelleyLedgerGlobals').
arbitraryGlobalsWithFixedEpochInfo :: Gen SL.Globals
arbitraryGlobalsWithFixedEpochInfo =
  SL.Globals
    <$> arbitraryFixedEpochInfo
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary

arbitraryFixedEpochInfo :: Monad m => Gen (EpochInfo m)
arbitraryFixedEpochInfo = fixedEpochInfo <$> arbitrary <*> arbitrary

{-------------------------------------------------------------------------------
  Versioned generators for serialisation
-------------------------------------------------------------------------------}

instance
  CanMock proto era =>
  Arbitrary
    (WithVersion ShelleyNodeToClientVersion (SomeBlockQuery (BlockQuery (ShelleyBlock proto era))))
  where
  arbitrary = WithVersion <$> arbitrary <*> arbitrary
