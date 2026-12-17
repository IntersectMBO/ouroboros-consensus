{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Test.Consensus.Byron.Examples
  ( -- * Setup
    topLevelConfig
  , blockConfig
  , codecConfig
  , leaderCredentials
  , ledgerConfig
  , secParam
  , windowSize

    -- * Examples
  , exampleApplyTxErr
  , exampleChainDepState
  , exampleExtLedgerState
  , exampleGenTx
  , exampleGenTxId
  , exampleHeaderHash
  , exampleHeaderState
  , exampleLedgerState
  , examples
  ) where

import qualified Cardano.Chain.Block as CC.Block
import qualified Cardano.Chain.Byron.API as CC
import qualified Cardano.Chain.Common as CC
import qualified Cardano.Chain.UTxO as CC
import qualified Cardano.Chain.Update.Validation.Interface as CC.UPI
import Cardano.Ledger.BaseTypes (knownNonZeroBounded)
import Control.Monad.Except (runExcept)
import qualified Data.Map.Strict as Map
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Byron.Crypto.DSIGN (SignKeyDSIGN (..))
import Ouroboros.Consensus.Byron.Ledger
import Ouroboros.Consensus.Byron.Node
  ( ByronLeaderCredentials (..)
  )
import Ouroboros.Consensus.Config
import Ouroboros.Consensus.HeaderValidation
import Ouroboros.Consensus.Ledger.Abstract
import Ouroboros.Consensus.Ledger.Extended
import Ouroboros.Consensus.Ledger.Peras (initPerasState)
import Ouroboros.Consensus.Ledger.Query
import Ouroboros.Consensus.Ledger.Tables.Utils
import Ouroboros.Consensus.Node.ProtocolInfo
  ( NumCoreNodes (NumCoreNodes)
  )
import Ouroboros.Consensus.NodeId
import Ouroboros.Consensus.Protocol.Abstract
import Ouroboros.Consensus.Protocol.PBFT
import qualified Ouroboros.Consensus.Protocol.PBFT.State as S
import Ouroboros.Consensus.Storage.Serialisation
import Ouroboros.Network.Block (Serialised (..), mkSerialised)
import qualified Test.Cardano.Chain.Common.Example as CC
import qualified Test.Cardano.Chain.Genesis.Dummy as CC
import qualified Test.Cardano.Chain.UTxO.Example as CC
import qualified Test.Cardano.Chain.Update.Example as CC
import Test.ThreadNet.Infra.Byron.Genesis (byronPBftParams)
import Test.ThreadNet.Infra.Byron.ProtocolInfo (mkLeaderCredentials)
import Test.Util.Serialisation.Examples
  ( Examples (Examples)
  , Labelled
  , labelled
  , topLevelQueries
  , unlabelled
  )
import qualified Test.Util.Serialisation.Examples as Examples
import Test.Util.Serialisation.SomeResult (SomeResult (..))

{-------------------------------------------------------------------------------
  Setup
-------------------------------------------------------------------------------}

-- | Note that we must use the same value for the 'SecurityParam' as for the
-- 'S.WindowSize', because 'decodeByronChainDepState' only takes the
-- 'SecurityParam' and uses it as the basis for the 'S.WindowSize'.
secParam :: SecurityParam
secParam = SecurityParam $ knownNonZeroBounded @2

windowSize :: S.WindowSize
windowSize = S.WindowSize 2

topLevelConfig :: TopLevelConfig ByronBlock
topLevelConfig =
  TopLevelConfig
    { topLevelConfigProtocol = pbftConfig
    , topLevelConfigLedger = CC.dummyConfig
    , topLevelConfigBlock = blockConfig
    , topLevelConfigCodec = codecConfig
    , topLevelConfigStorage = ByronStorageConfig blockConfig
    , topLevelConfigCheckpoints = emptyCheckpointsMap
    }

pbftConfig :: ConsensusConfig (PBft c)
pbftConfig = PBftConfig{pbftParams = byronPBftParams secParam (NumCoreNodes 1)}

blockConfig :: BlockConfig ByronBlock
blockConfig =
  ByronConfig
    { byronGenesisConfig = CC.dummyConfig
    , byronProtocolVersion = CC.exampleProtocolVersion
    , byronSoftwareVersion = CC.exampleSoftwareVersion
    }

codecConfig :: CodecConfig ByronBlock
codecConfig = mkByronCodecConfig CC.dummyConfig

ledgerConfig :: LedgerConfig ByronBlock
ledgerConfig = CC.dummyConfig

leaderCredentials :: ByronLeaderCredentials
leaderCredentials =
  mkLeaderCredentials
    CC.dummyConfig
    CC.dummyGeneratedSecrets
    (CoreNodeId 0)

{-------------------------------------------------------------------------------
  Examples
-------------------------------------------------------------------------------}

examples :: Examples ByronBlock
examples =
  Examples
    { exampleBlock = regularAndEBB exampleBlock exampleEBB
    , exampleSerialisedBlock = regularAndEBB exampleSerialisedBlock exampleSerialisedEBB
    , exampleHeader = regularAndEBB exampleHeader exampleEBBHeader
    , exampleSerialisedHeader = regularAndEBB exampleSerialisedHeader exampleSerialisedEBBHeader
    , exampleHeaderHash = unlabelled exampleHeaderHash
    , exampleGenTx = unlabelled exampleGenTx
    , exampleGenTxId = unlabelled exampleGenTxId
    , exampleApplyTxErr = unlabelled exampleApplyTxErr
    , exampleQuery = unlabelled exampleQuery
    , exampleTopLevelQuery = topLevelQueries
    , exampleResult = unlabelled exampleResult
    , exampleAnnTip = unlabelled exampleAnnTip
    , exampleLedgerConfig = unlabelled ledgerConfig
    , exampleLedgerState = unlabelled $ forgetLedgerTables exampleLedgerState
    , exampleChainDepState = unlabelled exampleChainDepState
    , exampleExtLedgerState = unlabelled $ forgetLedgerTables exampleExtLedgerState
    , exampleSlotNo = unlabelled exampleSlotNo
    }
 where
  regularAndEBB :: a -> a -> Labelled a
  regularAndEBB regular ebb = labelled [("regular", regular), ("EBB", ebb)]

  exampleQuery = SomeBlockQuery GetUpdateInterfaceState
  exampleResult = SomeResult GetUpdateInterfaceState exampleUPIState

exampleBlock :: ByronBlock
exampleBlock =
  forgeRegularBlock $
    ForgeBlockArgs
      { fbConfig = topLevelConfig
      , fbCurrentBlockNo = BlockNo 1
      , fbCurrentSlotNo = SlotNo 1
      , fbPerasCert = Nothing -- Doesn't support Peras
      , fbCurrentTickedLedgerState =
          forgetLedgerTables $
            applyChainTick OmitLedgerEvents ledgerConfig (SlotNo 1) (forgetLedgerTables ledgerStateAfterEBB)
      , fbTxs = [ValidatedByronTx exampleGenTx]
      , fbEbTxs = []
      , fbLeiosCert = Nothing
      , fbIsLeader = fakeMkIsLeader leaderCredentials
      }
 where
  -- \| Normally, we'd have to use 'checkIsLeader' to produce this proof.
  fakeMkIsLeader (ByronLeaderCredentials signKey dlgCert _ _) =
    PBftIsLeader
      { pbftIsLeaderSignKey = SignKeyByronDSIGN signKey
      , pbftIsLeaderDlgCert = dlgCert
      }

exampleEBB :: ByronBlock
exampleEBB = forgeEBB blockConfig (SlotNo 0) (BlockNo 0) GenesisHash

exampleSerialisedBlock :: Serialised ByronBlock
exampleSerialisedBlock = mkSerialised (encodeDisk codecConfig) exampleBlock

exampleSerialisedEBB :: Serialised ByronBlock
exampleSerialisedEBB = mkSerialised (encodeDisk codecConfig) exampleEBB

exampleHeader :: Header ByronBlock
exampleHeader = getHeader exampleBlock

exampleEBBHeader :: Header ByronBlock
exampleEBBHeader = getHeader exampleEBB

exampleSerialisedHeader :: SerialisedHeader ByronBlock
exampleSerialisedHeader =
  SerialisedHeaderFromDepPair $ encodeDepPair codecConfig (unnest exampleHeader)

exampleSerialisedEBBHeader :: SerialisedHeader ByronBlock
exampleSerialisedEBBHeader =
  SerialisedHeaderFromDepPair $ encodeDepPair codecConfig (unnest exampleEBBHeader)

exampleAnnTip :: AnnTip ByronBlock
exampleAnnTip =
  AnnTip
    { annTipSlotNo = SlotNo 37
    , annTipBlockNo = BlockNo 23
    , annTipInfo = TipInfoIsEBB exampleHeaderHash IsNotEBB
    }

exampleChainDepState :: ChainDepState (BlockProtocol ByronBlock)
exampleChainDepState = S.fromList signers
 where
  signers = map (`S.PBftSigner` CC.exampleKeyHash) [1 .. 4]

emptyLedgerState :: LedgerState ByronBlock ValuesMK
emptyLedgerState =
  ByronLedgerState
    { byronLedgerTipBlockNo = Origin
    , byronLedgerState = initState
    , byronLedgerTransition = ByronTransitionInfo Map.empty
    }
 where
  initState :: CC.Block.ChainValidationState
  Right initState =
    runExcept $
      CC.Block.initialChainValidationState ledgerConfig

ledgerStateAfterEBB :: LedgerState ByronBlock ValuesMK
ledgerStateAfterEBB =
  applyDiffs emptyLedgerState
    . reapplyLedgerBlock OmitLedgerEvents ledgerConfig exampleEBB
    . applyDiffs emptyLedgerState
    . applyChainTick OmitLedgerEvents ledgerConfig (SlotNo 0)
    . forgetLedgerTables
    $ emptyLedgerState

exampleLedgerState :: LedgerState ByronBlock ValuesMK
exampleLedgerState =
  applyDiffs emptyLedgerState
    . reapplyLedgerBlock OmitLedgerEvents ledgerConfig exampleBlock
    . applyDiffs ledgerStateAfterEBB
    . applyChainTick OmitLedgerEvents ledgerConfig (SlotNo 1)
    . forgetLedgerTables
    $ ledgerStateAfterEBB

exampleHeaderState :: HeaderState ByronBlock
exampleHeaderState = HeaderState (NotOrigin exampleAnnTip) exampleChainDepState

exampleExtLedgerState :: ExtLedgerState ByronBlock ValuesMK
exampleExtLedgerState =
  let ledgerState = exampleLedgerState
      headerState = exampleHeaderState
      perasState = initPerasState topLevelConfig ledgerState headerState
   in ExtLedgerState
        { ledgerState
        , headerState
        , perasState
        }

exampleHeaderHash :: ByronHash
exampleHeaderHash = blockHash exampleBlock

exampleGenTx :: GenTx ByronBlock
exampleGenTx = ByronTx CC.exampleTxId (CC.annotateTxAux CC.exampleTxAux)

exampleGenTxId :: TxId (GenTx ByronBlock)
exampleGenTxId = ByronTxId CC.exampleTxId

exampleUPIState :: CC.UPI.State
exampleUPIState = CC.UPI.initialState ledgerConfig

exampleApplyTxErr :: CC.ApplyMempoolPayloadErr
exampleApplyTxErr =
  CC.MempoolTxErr $
    CC.UTxOValidationTxValidationError $
      CC.TxValidationLovelaceError "a" $
        CC.LovelaceOverflow 0

exampleSlotNo :: SlotNo
exampleSlotNo = SlotNo 42
