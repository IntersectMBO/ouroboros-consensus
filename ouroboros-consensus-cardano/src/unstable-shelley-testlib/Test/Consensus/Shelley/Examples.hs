{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Consensus.Shelley.Examples
  ( -- * Setup
    codecConfig
  , Shelley.testShelleyGenesis

    -- * Examples
  , examplesAllegra
  , examplesAlonzo
  , examplesBabbage
  , examplesConway
  , examplesDijkstra
  , examplesMary
  , examplesShelley
  ) where

import qualified Cardano.Crypto.Hash as Hash
import qualified Cardano.Ledger.BaseTypes as SL
import qualified Cardano.Ledger.Block as SL
import qualified Cardano.Ledger.Conway.Governance as CG
import qualified Cardano.Ledger.Conway.State as CG
import Cardano.Ledger.Core
import Cardano.Ledger.Hashes (unsafeMakeSafeHash)
import qualified Cardano.Ledger.Shelley.API as SL
import Cardano.Ledger.State (EraGov, unPoolDistr)
import Cardano.Protocol.Crypto (StandardCrypto)
import qualified Cardano.Protocol.Leios.BlockHeader as Leios
import Cardano.Protocol.Praos.BlockHeader
  ( HeaderBody (HeaderBody)
  )
import qualified Cardano.Protocol.Praos.BlockHeader as Praos
import qualified Cardano.Protocol.TPraos.BlockHeader as SL
import Cardano.Slotting.EpochInfo (fixedEpochInfo)
import Cardano.Slotting.Time (mkSlotLength)
import Data.Coerce (coerce)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.HeaderValidation
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.Peras (PerasState (..))
import Ouroboros.Consensus.Ledger.Query
import Ouroboros.Consensus.Ledger.SupportsMempool
import Ouroboros.Consensus.Ledger.Tables hiding (TxIn)
import Ouroboros.Consensus.Ledger.Tables.Utils
import Ouroboros.Consensus.Peras.Context
  ( PerasEpochContextResolver (PerasEpochContextResolverError)
  )
import Ouroboros.Consensus.Protocol.Abstract (TranslateProto, translateChainDepState)
import Ouroboros.Consensus.Protocol.Praos (Praos)
import Ouroboros.Consensus.Protocol.Praos.Common
import Ouroboros.Consensus.Protocol.Praos2 (Praos2)
import Ouroboros.Consensus.Protocol.TPraos
  ( TPraos
  , TPraosState (TPraosState)
  )
import Ouroboros.Consensus.Shelley.Eras (DijkstraEra)
import Ouroboros.Consensus.Shelley.HFEras
import Ouroboros.Consensus.Shelley.Ledger
import Ouroboros.Consensus.Shelley.Protocol.TPraos ()
import Ouroboros.Consensus.Storage.Serialisation
import Ouroboros.Consensus.Util.Time (secondsToNominalDiffTime)
import Ouroboros.Network.Block (mkSerialised)
import Ouroboros.Network.Magic (NetworkMagic (..))
import Ouroboros.Network.PeerSelection.LedgerPeers.Type
import Ouroboros.Network.PeerSelection.RelayAccessPoint
import qualified Test.Cardano.Ledger.Babbage.Examples as Babbage
import qualified Test.Cardano.Ledger.Conway.Examples as Conway
import qualified Test.Cardano.Ledger.Dijkstra.Examples as Dijkstra
import qualified Test.Cardano.Ledger.Shelley.Examples as Shelley
import Test.Cardano.Protocol.TPraos.Examples
  ( ProtocolLedgerExamples (..)
  , ledgerExamplesAllegra
  , ledgerExamplesAlonzo
  , ledgerExamplesMary
  , ledgerExamplesShelley
  , ledgerExamplesTPraos
  )
import Test.Consensus.Shelley.MempoolTx (mkTestShelleyTx)
import Test.Util.Orphans.Arbitrary ()
import Test.Util.Serialisation.Examples
  ( Examples (..)
  , Labelled
  , labelled
  , topLevelQueries
  , unlabelled
  )
import Test.Util.Serialisation.SomeResult (SomeResult (..))

{-------------------------------------------------------------------------------
  Examples
-------------------------------------------------------------------------------}

codecConfig :: CodecConfig StandardShelleyBlock
codecConfig = ShelleyCodecConfig

{-------------------------------------------------------------------------------
  Queries

  We list every constructor of 'BlockQuery', because the CBOR tag of each one is
  ours and a golden file is the only thing that catches a tag being reordered or
  reassigned. The arguments are mostly empty: the tag and the shape of the
  argument are what we want to pin, and the example ledger state does not give
  us interesting addresses or transaction inputs.
-------------------------------------------------------------------------------}

-- | The queries an era adds to 'eraIndependentQueries'.
--
-- The argument is the pool ids that the example ledger state knows about, for
-- the queries that take one.
type EraQueries proto era =
  [SL.KeyHash SL.StakePool] ->
  Labelled (SomeBlockQuery (BlockQuery (ShelleyBlock proto era)))

-- | For the eras before Conway, which add no queries of their own.
noEraQueries :: EraQueries proto era
noEraQueries _ = mempty

-- | The queries that every Shelley-based era supports.
eraIndependentQueries ::
  EraGov era =>
  -- | Credentials to ask the non-myopic member rewards for
  Set (Either SL.Coin (SL.Credential SL.Staking)) ->
  Labelled (SomeBlockQuery (BlockQuery (ShelleyBlock proto era)))
eraIndependentQueries rewardsCredentials =
  labelled
    [ ("GetLedgerTip", SomeBlockQuery GetLedgerTip)
    , ("GetEpochNo", SomeBlockQuery GetEpochNo)
    , ("GetNonMyopicMemberRewards", SomeBlockQuery $ GetNonMyopicMemberRewards rewardsCredentials)
    , ("GetCurrentPParams", SomeBlockQuery GetCurrentPParams)
    , ("GetUTxOByAddress", SomeBlockQuery $ GetUTxOByAddress Set.empty)
    , ("GetUTxOWhole", SomeBlockQuery GetUTxOWhole)
    , ("DebugEpochState", SomeBlockQuery DebugEpochState)
    , ("GetCBOR", SomeBlockQuery (GetCBOR GetLedgerTip))
    ,
      ( "GetFilteredDelegationsAndRewardAccounts"
      , SomeBlockQuery $ GetFilteredDelegationsAndRewardAccounts Set.empty
      )
    , ("GetGenesisConfig", SomeBlockQuery GetGenesisConfig)
    , ("DebugNewEpochState", SomeBlockQuery DebugNewEpochState)
    , ("DebugChainDepState", SomeBlockQuery DebugChainDepState)
    , ("GetRewardProvenance", SomeBlockQuery GetRewardProvenance)
    , ("GetUTxOByTxIn", SomeBlockQuery $ GetUTxOByTxIn Set.empty)
    , ("GetStakePools", SomeBlockQuery GetStakePools)
    , ("GetStakePoolParams", SomeBlockQuery $ GetStakePoolParams Set.empty)
    , ("GetRewardInfoPools", SomeBlockQuery GetRewardInfoPools)
    , ("GetPoolState", SomeBlockQuery $ GetPoolState Nothing)
    , ("GetStakeSnapshots", SomeBlockQuery $ GetStakeSnapshots Nothing)
    , ("GetStakeDelegDeposits", SomeBlockQuery $ GetStakeDelegDeposits Set.empty)
    , ("GetGovState", SomeBlockQuery GetGovState)
    , ("GetAccountState", SomeBlockQuery GetAccountState)
    , ("GetFuturePParams", SomeBlockQuery GetFuturePParams)
    , ("GetBigLedgerPeerSnapshot", SomeBlockQuery (GetLedgerPeerSnapshot SingBigLedgerPeers))
    , ("GetAllLedgerPeerSnapshot", SomeBlockQuery (GetLedgerPeerSnapshot SingAllLedgerPeers))
    , ("GetPoolDistr2", SomeBlockQuery $ GetPoolDistr2 Nothing)
    , ("GetStakeDistribution2", SomeBlockQuery GetStakeDistribution2)
    , ("GetMaxMajorProtocolVersion", SomeBlockQuery GetMaxMajorProtocolVersion)
    ]

-- | The queries that Conway introduced, which the later eras also support.
conwayQueries ::
  (CG.ConwayEraGov era, CG.ConwayEraCertState era) =>
  EraQueries proto era
conwayQueries poolIds =
  labelled $
    [ ("GetConstitution", SomeBlockQuery GetConstitution)
    , ("GetDRepState", SomeBlockQuery $ GetDRepState Set.empty)
    , ("GetDRepStakeDistr", SomeBlockQuery $ GetDRepStakeDistr Set.empty)
    ,
      ( "GetCommitteeMembersState"
      , SomeBlockQuery $ GetCommitteeMembersState Set.empty Set.empty Set.empty
      )
    , ("GetFilteredVoteDelegatees", SomeBlockQuery $ GetFilteredVoteDelegatees Set.empty)
    , ("GetSPOStakeDistr", SomeBlockQuery $ GetSPOStakeDistr Set.empty)
    , ("GetProposals", SomeBlockQuery $ GetProposals Set.empty)
    , ("GetRatifyState", SomeBlockQuery GetRatifyState)
    , ("GetDRepDelegations", SomeBlockQuery $ GetDRepDelegations Set.empty)
    ]
      ++ [ ("QueryStakePoolDefaultVote", SomeBlockQuery $ QueryStakePoolDefaultVote poolId)
         | poolId <- take 1 poolIds
         ]

-- | NOTE: we use 'genesisPerasState' rather than 'initPerasState' in this
-- module, because the latter requires a 'TopLevelConfig', which we don't have.
-- This is fine because the header state is 'genesisHeaderState', i.e. the chain
-- tip is at 'Origin', in which case 'initPerasState' ignores its config
-- and returns 'genesisPerasState' anyway. The Peras epoch context
-- resolver is then properly initialised when ticking to the slot of the
-- first block, as ticking from 'Origin' always counts as crossing an epoch
-- boundary (see 'tickPerasEpochContextResolver').
genesisPerasState :: PerasState blk
genesisPerasState =
  PerasState
    { perasEpochContextResolver =
        PerasEpochContextResolverError
          "Chain tip slot is at the origin; cannot initialize a proper Peras epoch context resolver."
    , latestPerasCertOnChainRound = SNothing
    }

fromShelleyLedgerExamples ::
  forall era.
  ShelleyCompatible (TPraos StandardCrypto) era =>
  EraQueries (TPraos StandardCrypto) era ->
  ProtocolLedgerExamples (SL.BHeader StandardCrypto) era ->
  Examples (ShelleyBlock (TPraos StandardCrypto) era)
fromShelleyLedgerExamples
  eraQueries
  ProtocolLedgerExamples
    { pleLedgerExamples = Shelley.LedgerExamples{..}
    , ..
    } =
    Examples
      { exampleBlock = unlabelled blk
      , exampleSerialisedBlock = unlabelled serialisedBlock
      , exampleHeader = unlabelled $ getHeader blk
      , exampleSerialisedHeader = unlabelled serialisedHeader
      , exampleHeaderHash = unlabelled hash
      , exampleGenTx = unlabelled tx
      , exampleGenTxId = unlabelled $ txId tx
      , exampleApplyTxErr = unlabelled leApplyTxError
      , exampleQuery = queries
      , exampleTopLevelQuery = topLevelQueries
      , exampleResult = results
      , exampleAnnTip = unlabelled annTip
      , exampleLedgerState = unlabelled ledgerState
      , exampleChainDepState = unlabelled chainDepState
      , exampleExtLedgerState = unlabelled extLedgerState
      , exampleSlotNo = unlabelled slotNo
      , exampleLedgerConfig = unlabelled ledgerConfig
      }
   where
    ccfg :: CodecConfig (ShelleyBlock (TPraos StandardCrypto) era)
    ccfg = ShelleyCodecConfig
    emptyTx = mkBasicTx mkBasicTxBody
    blk = mkShelleyBlock pleBlock
    hash = ShelleyHash $ SL.unHashHeader pleHashHeader
    serialisedBlock = mkSerialised (encodeDisk ccfg) blk
    tx = mkTestShelleyTx emptyTx
    slotNo = SlotNo 42
    serialisedHeader =
      SerialisedHeaderFromDepPair $ encodeDepPair ccfg (unnest (getHeader blk))
    queries =
      eraIndependentQueries leRewardsCredentials
        <> eraQueries (Map.keys (unPoolDistr lePoolDistr))
    results =
      labelled
        [ ("LedgerTip", SomeResult GetLedgerTip (blockPoint blk))
        , ("GenesisConfig", SomeResult GetGenesisConfig (compactGenesis leShelleyGenesis))
        ,
          ( "GetBigLedgerPeerSnapshot"
          , SomeResult
              (GetLedgerPeerSnapshot SingBigLedgerPeers)
              ( LedgerBigPeerSnapshotV23
                  (BlockPoint slotNo (RawBlockHash "<BLOCK HASH, padded to 32 bytes>"))
                  (NetworkMagic 42)
                  [
                    ( AccPoolStake 0.9
                    ,
                      ( PoolStake 0.9
                      , LedgerRelayAccessAddress (IPv4 "1.1.1.1") 1234 :| []
                      )
                    )
                  ]
              )
          )
        ,
          ( "GetAllLedgerPeerSnapshot"
          , SomeResult
              (GetLedgerPeerSnapshot SingAllLedgerPeers)
              ( LedgerAllPeerSnapshotV23
                  (BlockPoint slotNo (RawBlockHash "<BLOCK HASH, padded to 32 bytes>"))
                  (NetworkMagic 42)
                  [
                    ( PoolStake 0.9
                    , LedgerRelayAccessAddress (IPv4 "1.1.1.1") 1234 :| []
                    )
                  ]
              )
          )
        ,
          ( "GetBigLedgerPeerSnapshotAtOrigin"
          , SomeResult
              (GetLedgerPeerSnapshot SingBigLedgerPeers)
              (LedgerBigPeerSnapshotV23 GenesisPoint (NetworkMagic 42) [])
          )
        ,
          ( "MaxMajorProtocolVersion"
          , SomeResult GetMaxMajorProtocolVersion $ MaxMajorProtVer (maxBound @SL.Version)
          )
        ]
    annTip =
      AnnTip
        { annTipSlotNo = SlotNo 14
        , annTipBlockNo = BlockNo 6
        , annTipInfo = hash
        }
    ledgerState =
      ShelleyLedgerState
        { shelleyLedgerTip =
            NotOrigin
              ShelleyTip
                { shelleyTipSlotNo = SlotNo 9
                , shelleyTipBlockNo = BlockNo 3
                , shelleyTipHash = hash
                }
        , shelleyLedgerState = leNewEpochState
        , shelleyLedgerTransition = ShelleyTransitionInfo{shelleyAfterVoting = 0}
        , shelleyLedgerTables = LedgerTables EmptyMK
        }
    chainDepState = TPraosState (NotOrigin 1) pleChainDepState
    extLedgerState =
      let headerState = genesisHeaderState chainDepState
          perasState = genesisPerasState
       in ExtLedgerState
            { ledgerState
            , headerState
            , perasState
            }

    ledgerConfig = exampleShelleyLedgerConfig leTranslationContext

fromShelleyLedgerExamplesPraos ::
  ShelleyCompatible (Praos StandardCrypto) era =>
  EraQueries (Praos StandardCrypto) era ->
  ProtocolLedgerExamples (SL.BHeader StandardCrypto) era ->
  Examples (ShelleyBlock (Praos StandardCrypto) era)
fromShelleyLedgerExamplesPraos = fromShelleyLedgerExamplesPolyPraos translatePraosHeader

-- | TODO Factor this out into something nicer.
fromShelleyLedgerExamplesPolyPraos ::
  forall proto era.
  ( ShelleyCompatible proto era
  , TranslateProto (TPraos StandardCrypto) proto era
  ) =>
  -- | Rebuild the example's TPraos header as this protocol's header
  (SL.BHeader StandardCrypto -> ShelleyProtocolHeader proto) ->
  EraQueries proto era ->
  ProtocolLedgerExamples (SL.BHeader StandardCrypto) era ->
  Examples (ShelleyBlock proto era)
fromShelleyLedgerExamplesPolyPraos
  translateHeader
  eraQueries
  ProtocolLedgerExamples
    { pleLedgerExamples = Shelley.LedgerExamples{..}
    , ..
    } =
    Examples
      { exampleBlock = unlabelled blk
      , exampleSerialisedBlock = unlabelled serialisedBlock
      , exampleHeader = unlabelled $ getHeader blk
      , exampleSerialisedHeader = unlabelled serialisedHeader
      , exampleHeaderHash = unlabelled hash
      , exampleGenTx = unlabelled tx
      , exampleGenTxId = unlabelled $ txId tx
      , exampleApplyTxErr = unlabelled leApplyTxError
      , exampleQuery = queries
      , exampleTopLevelQuery = topLevelQueries
      , exampleResult = results
      , exampleAnnTip = unlabelled annTip
      , exampleLedgerState = unlabelled ledgerState
      , exampleChainDepState = unlabelled chainDepState
      , exampleExtLedgerState = unlabelled extLedgerState
      , exampleSlotNo = unlabelled slotNo
      , exampleLedgerConfig = unlabelled ledgerConfig
      }
   where
    ccfg :: CodecConfig (ShelleyBlock proto era)
    ccfg = ShelleyCodecConfig
    emptyTx = mkBasicTx mkBasicTxBody
    blk =
      mkShelleyBlock $
        let SL.Block hdr1 bdy = pleBlock
         in SL.Block (translateHeader hdr1) bdy

    hash = ShelleyHash $ SL.unHashHeader pleHashHeader
    serialisedBlock = mkSerialised (encodeDisk ccfg) blk
    tx = mkTestShelleyTx emptyTx
    slotNo = SlotNo 42
    serialisedHeader =
      SerialisedHeaderFromDepPair $ encodeDepPair ccfg (unnest (getHeader blk))
    queries =
      eraIndependentQueries leRewardsCredentials
        <> eraQueries (Map.keys (unPoolDistr lePoolDistr))
    results =
      labelled
        [ ("LedgerTip", SomeResult GetLedgerTip (blockPoint blk))
        , ("GenesisConfig", SomeResult GetGenesisConfig (compactGenesis leShelleyGenesis))
        ,
          ( "GetBigLedgerPeerSnapshot"
          , SomeResult
              (GetLedgerPeerSnapshot SingBigLedgerPeers)
              ( LedgerBigPeerSnapshotV23
                  (BlockPoint slotNo (RawBlockHash "<BLOCK HASH, padded to 32 bytes>"))
                  (NetworkMagic 42)
                  [
                    ( AccPoolStake 0.9
                    ,
                      ( PoolStake 0.9
                      , LedgerRelayAccessAddress (IPv4 "1.1.1.1") 1234 :| []
                      )
                    )
                  ]
              )
          )
        ,
          ( "GetAllLedgerPeerSnapshot"
          , SomeResult
              (GetLedgerPeerSnapshot SingAllLedgerPeers)
              ( LedgerAllPeerSnapshotV23
                  (BlockPoint slotNo (RawBlockHash "<BLOCK HASH, padded to 32 bytes>"))
                  (NetworkMagic 42)
                  [
                    ( PoolStake 0.9
                    , LedgerRelayAccessAddress (IPv4 "1.1.1.1") 1234 :| []
                    )
                  ]
              )
          )
        ,
          ( "GetBigLedgerPeerSnapshotAtOrigin"
          , SomeResult
              (GetLedgerPeerSnapshot SingBigLedgerPeers)
              (LedgerBigPeerSnapshotV23 GenesisPoint (NetworkMagic 42) [])
          )
        ,
          ( "MaxMajorProtocolVersion"
          , SomeResult GetMaxMajorProtocolVersion $ MaxMajorProtVer (maxBound @SL.Version)
          )
        ]
    annTip =
      AnnTip
        { annTipSlotNo = SlotNo 14
        , annTipBlockNo = BlockNo 6
        , annTipInfo = hash
        }
    ledgerState =
      ShelleyLedgerState
        { shelleyLedgerTip =
            NotOrigin
              ShelleyTip
                { shelleyTipSlotNo = SlotNo 9
                , shelleyTipBlockNo = BlockNo 3
                , shelleyTipHash = hash
                }
        , shelleyLedgerState = leNewEpochState
        , shelleyLedgerTransition = ShelleyTransitionInfo{shelleyAfterVoting = 0}
        , shelleyLedgerTables = emptyLedgerTables
        }
    chainDepState =
      translateChainDepState (Proxy @(TPraos StandardCrypto, proto, era)) $
        TPraosState (NotOrigin 1) pleChainDepState
    extLedgerState =
      let headerState = genesisHeaderState chainDepState
          perasState = genesisPerasState
       in ExtLedgerState
            { ledgerState
            , headerState
            , perasState
            }

    ledgerConfig = exampleShelleyLedgerConfig leTranslationContext

-- | Rebuild a TPraos example header as a Praos one.
translatePraosHeader :: SL.BHeader StandardCrypto -> Praos.Header StandardCrypto
translatePraosHeader (SL.BHeader bhBody bhSig) =
  Praos.Header (praosHeaderBodyFromTPraos bhBody) (coerce bhSig)

praosHeaderBodyFromTPraos :: SL.BHBody StandardCrypto -> HeaderBody StandardCrypto
praosHeaderBodyFromTPraos bhBody =
  HeaderBody
    { hbBlockNo = SL.bheaderBlockNo bhBody
    , hbSlotNo = SL.bheaderSlotNo bhBody
    , hbPrev = SL.bheaderPrev bhBody
    , hbVk = SL.bheaderVk bhBody
    , hbVrfVk = SL.bheaderVrfVk bhBody
    , hbVrfRes = coerce $ SL.bheaderEta bhBody
    , hbBodySize = SL.bsize bhBody
    , hbBodyHash = SL.bhash bhBody
    , hbOCert = SL.bheaderOCert bhBody
    , hbProtVer = SL.bprotver bhBody
    }

fromShelleyLedgerExamplesPraos2 ::
  EraQueries (Praos2 StandardCrypto) DijkstraEra ->
  ProtocolLedgerExamples (SL.BHeader StandardCrypto) DijkstraEra ->
  Examples (ShelleyBlock (Praos2 StandardCrypto) DijkstraEra)
fromShelleyLedgerExamplesPraos2 =
  fromShelleyLedgerExamplesPolyPraos translateLeiosHeader

-- | As 'translatePraosHeader', with the Leios fields of an example block that
-- announces an endorser block. It carries no certificate, since the example
-- body has none and 'blockMatchesHeader' requires the two to agree.
translateLeiosHeader :: SL.BHeader StandardCrypto -> Leios.Header StandardCrypto
translateLeiosHeader (SL.BHeader bhBody bhSig) =
  Leios.Header hBody (coerce bhSig)
 where
  pb = praosHeaderBodyFromTPraos bhBody
  SL.ProtVer major minor = Praos.hbProtVer pb
  hBody =
    Leios.mkHeaderBody (Proxy @DijkstraEra) $
      Leios.HeaderBodyRaw
        { Leios.hbrBlockNo = Praos.hbBlockNo pb
        , Leios.hbrSlotNo = Praos.hbSlotNo pb
        , Leios.hbrPrev = Praos.hbPrev pb
        , Leios.hbrVk = Praos.hbVk pb
        , Leios.hbrVrfVk = Praos.hbVrfVk pb
        , Leios.hbrVrfRes = Praos.hbVrfRes pb
        , Leios.hbrBodySize = Praos.hbBodySize pb
        , Leios.hbrBodyHash = Praos.hbBodyHash pb
        , Leios.hbrOCert = Praos.hbOCert pb
        , Leios.hbrVersionInfo = SL.BlockHeaderVersionInfo (SL.getVersion32 major) minor
        , Leios.hbrBlockBodyContainsLeiosCert = False
        , Leios.hbrEbReferencesAnnouncement =
            SL.SJust $
              SL.EbReferencesAnnouncement
                { SL.ebReferencesAnnouncementHash =
                    unsafeMakeSafeHash $ Hash.castHash $ Praos.hbBodyHash pb
                , SL.ebReferencesAnnouncementSize = 123
                }
        }

examplesShelley :: Examples StandardShelleyBlock
examplesShelley = fromShelleyLedgerExamples noEraQueries ledgerExamplesShelley

examplesAllegra :: Examples StandardAllegraBlock
examplesAllegra = fromShelleyLedgerExamples noEraQueries ledgerExamplesAllegra

examplesMary :: Examples StandardMaryBlock
examplesMary = fromShelleyLedgerExamples noEraQueries ledgerExamplesMary

examplesAlonzo :: Examples StandardAlonzoBlock
examplesAlonzo = fromShelleyLedgerExamples noEraQueries ledgerExamplesAlonzo

examplesBabbage :: Examples StandardBabbageBlock
examplesBabbage = fromShelleyLedgerExamplesPraos noEraQueries (ledgerExamplesTPraos Babbage.ledgerExamples)

examplesConway :: Examples StandardConwayBlock
examplesConway = fromShelleyLedgerExamplesPraos conwayQueries (ledgerExamplesTPraos Conway.ledgerExamples)

examplesDijkstra :: Examples StandardDijkstraBlock
examplesDijkstra =
  fromShelleyLedgerExamplesPraos2 conwayQueries (ledgerExamplesTPraos Dijkstra.ledgerExamples)

exampleShelleyLedgerConfig :: TranslationContext era -> ShelleyLedgerConfig era
exampleShelleyLedgerConfig translationContext =
  ShelleyLedgerConfig
    { shelleyLedgerCompactGenesis = compactGenesis Shelley.testShelleyGenesis
    , shelleyLedgerGlobals =
        SL.mkShelleyGlobals
          Shelley.testShelleyGenesis
          epochInfo
    , shelleyLedgerTranslationContext = translationContext
    }
 where
  epochInfo = fixedEpochInfo (EpochSize 4) slotLength
  slotLength = mkSlotLength (secondsToNominalDiffTime 7)
