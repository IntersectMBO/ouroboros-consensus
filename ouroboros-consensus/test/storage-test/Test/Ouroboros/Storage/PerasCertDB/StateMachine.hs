{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

#if !MIN_VERSION_QuickCheck(2,16,0)
{-# OPTIONS_GHC -Wno-dodgy-imports #-}
#endif

module Test.Ouroboros.Storage.PerasCertDB.StateMachine (tests) where

import Control.Monad (join)
import Control.Monad.State
import Control.Tracer (nullTracer)
import Data.Containers.NonEmpty (HasNonEmpty (..))
import Data.Function ((&))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NESet
import Data.Word (Word64)
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
  ( RelativeTime (..)
  , WithArrivalTime (..)
  )
import Ouroboros.Consensus.Peras.Cert.Mock (MockPerasCert (..))
import Ouroboros.Consensus.Peras.Weight (PerasWeightSnapshot)
import qualified Ouroboros.Consensus.Storage.PerasCertDB as PerasCertDB
import Ouroboros.Consensus.Storage.PerasCertDB.API
  ( AddPerasCertResult (..)
  , PerasCertDB
  )
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.Orphans ()
import Ouroboros.Consensus.Util.STM
import System.FS.API (SomeHasFS (..))
import qualified System.FS.Sim.MockFS as MockFS
import System.FS.Sim.STM (simHasFS')
import Test.Ouroboros.Storage.Orphans ()
import qualified Test.Ouroboros.Storage.PerasCertDB.Model as Model
import Test.QuickCheck hiding (Some (..))
import qualified Test.QuickCheck.Monadic as QC
import Test.QuickCheck.StateModel
import Test.Tasty
import Test.Tasty.QuickCheck hiding (Some (..))
import Test.Util.TestBlock (CodecConfig (TestBlockCodecConfig), TestBlock, TestHash (..))
import Test.Util.TestEnv (adjustQuickCheckTests)

tests :: TestTree
tests =
  testGroup
    "PerasCertDB"
    [ adjustQuickCheckTests (* 100) $ testProperty "q-d" $ prop_qd
    ]

perasTestParams :: PerasParams TestBlock
perasTestParams = defaultPerasParams

prop_qd :: Actions Model -> Property
prop_qd actions = QC.monadic f $ property () <$ runActions actions
 where
  f :: StateT SUT IO Property -> Property
  f m = ioProperty $ do
    -- The file system outlives the database instances of a run, so that
    -- certificates persisted by one instance are restored by the next one.
    hasFS <- simHasFS' MockFS.empty
    evalStateT m SUT{sutHasFS = SomeHasFS hasFS, sutDB = error "unreachable"}

-- | The state of the system under test.
data SUT = SUT
  { sutHasFS :: SomeHasFS IO
  , sutDB :: PerasCertDB IO TestBlock
  -- ^ Only available when the database is open.
  }

newtype Model = Model (Model.Model TestBlock) deriving (Show, Generic)

instance StateModel Model where
  data Action Model a where
    OpenDB :: Action Model ()
    CloseDB :: Action Model ()
    AddCert :: WithArrivalTime (ValidatedPerasCert TestBlock) -> Action Model AddPerasCertResult
    GetWeightSnapshot :: Action Model (PerasWeightSnapshot TestBlock)
    GetLatestCertSeen ::
      Action Model (Maybe (WithArrivalTime (ValidatedPerasCert TestBlock)))
    GarbageCollect :: SlotNo -> Action Model ()

  arbitraryAction _ (Model model)
    | model.open =
        frequency
          [ (20, Some <$> genAddCert)
          , (20, pure $ Some GetWeightSnapshot)
          , (10, pure $ Some GetLatestCertSeen)
          , (5, Some . GarbageCollect . SlotNo <$> arbitrary)
          , (2, pure $ Some CloseDB)
          ]
    | otherwise = pure $ Some OpenDB
   where
    genRelativeTime :: Gen RelativeTime
    genRelativeTime = RelativeTime . fromIntegral <$> arbitrary @Word64

    genAddCert = do
      roundNo <- genRoundNo
      boostedBlock <- genPoint
      voters <- genVoters
      now <- genRelativeTime
      let certWithTime =
            WithArrivalTime now $
              ValidatedPerasCert
                { vpcCert =
                    MockPerasCert
                      { mockCertRound = roundNo
                      , mockCertBlock = boostedBlock
                      , mockCertVoters = voters
                      }
                , vpcCertBoost = perasWeight perasTestParams
                }
      pure (AddCert certWithTime)

    -- Generators are heavily skewed toward collisions, to get equivocating certificates
    -- and certificates boosting the same block
    genPoint :: Gen (Point TestBlock)
    genPoint =
      oneof
        [ return GenesisPoint
        , BlockPoint <$> (SlotNo <$> arbitrary) <*> genHash
        ]
    genRoundNo :: Gen (PerasRoundNo)
    genRoundNo =
      frequency
        [ (1, pure $ PerasRoundNo 1)
        , (1, pure $ PerasRoundNo 2)
        , (8, PerasRoundNo <$> arbitrary)
        ]
    genHash = TestHash . NE.fromList . getNonEmpty <$> arbitrary

    genVoters :: Gen (NE (Set PerasSeatIndex))
    genVoters =
      NESet.fromList <$> (liftA2 (NE.:|) genSeatIndex (listOf genSeatIndex))

    genSeatIndex = PerasSeatIndex <$> arbitrary

  initialState = Model Model.initModel

  nextState (Model model) action _ = Model $ case action of
    OpenDB -> Model.openDB model
    CloseDB -> Model.closeDB model
    AddCert cert -> snd $ Model.addCert model cert
    GetWeightSnapshot -> model
    GetLatestCertSeen -> model
    GarbageCollect slotNo -> Model.garbageCollect slotNo model

  precondition (Model model) = \case
    OpenDB -> not model.open
    action ->
      model.open && case action of
        -- A certificate for a round that has already been stored must not be
        -- equivocating, i.e. it must boost the same block, as the Peras
        -- protocol guarantees that all certificates for a round do so.
        --
        -- Moreover, the round must still be in memory: re-adding a
        -- certificate for a garbage-collected round is not considered, as the
        -- ChainDB never does so (it ignores certificates boosting blocks older
        -- than its immutable tip).
        AddCert cert -> case Map.lookup (getPerasCertRound cert) model.persisted of
          Nothing -> True
          Just stored ->
            model.certs `Model.hasRoundNo` cert
              && getPerasCertPoint stored == getPerasCertPoint cert
        CloseDB -> True
        GetWeightSnapshot -> True
        GetLatestCertSeen -> True
        GarbageCollect _slotNo -> True

deriving stock instance Show (Action Model a)
deriving stock instance Eq (Action Model a)

instance HasVariables (Action Model a) where
  getAllVariables _ = mempty

instance RunModel Model (StateT SUT IO) where
  perform _ action _ = case action of
    OpenDB -> do
      hasFS <- gets sutHasFS
      perasCertDB <-
        lift $
          PerasCertDB.createDB $
            PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig hasFS
      modify $ \sut -> sut{sutDB = perasCertDB}
    -- The database holds no resources, so closing it amounts to forgetting it.
    CloseDB ->
      modify $ \sut -> sut{sutDB = error "unreachable"}
    AddCert cert -> do
      perasCertDB <- gets sutDB
      res <- lift $ join $ atomically $ PerasCertDB.addCert perasCertDB cert
      pure res
    GetWeightSnapshot -> do
      perasCertDB <- gets sutDB
      lift $ atomically $ forgetFingerprint <$> PerasCertDB.getWeightSnapshot perasCertDB
    GetLatestCertSeen -> do
      perasCertDB <- gets sutDB
      lift $ atomically $ PerasCertDB.getLatestCertSeen perasCertDB
    GarbageCollect slotNo -> do
      perasCertDB <- gets sutDB
      lift $ join $ atomically $ PerasCertDB.garbageCollect perasCertDB slotNo

  postcondition (Model model, _) (AddCert cert) _ actual = do
    let expected = fst $ Model.addCert model cert
    counterexamplePost $ show expected <> " /= " <> show actual
    pure $ expected == actual
  postcondition (Model model, _) GetWeightSnapshot _ actual = do
    let expected = Model.getWeightSnapshot model
    counterexamplePost $ "Model: " <> show expected
    counterexamplePost $ "SUT: " <> show actual
    pure $ expected == actual
  postcondition (Model model, _) GetLatestCertSeen _ actual = do
    let expected = Model.getLatestCertSeen model
    counterexamplePost $ "Model: " <> show expected
    counterexamplePost $ "SUT: " <> show actual
    pure $ expected == actual
  postcondition _ _ _ _ = pure True

  monitoring (Model model, _) (AddCert cert) _ _ prop =
    prop
      & tabulate
        "Certificate round collision"
        [show $ model.certs `Model.hasRoundNo` cert]
      & tabulate
        "Certificate block collision"
        [ show $
            Set.member
              (getPerasCertPoint cert)
              (Set.map getPerasCertPoint model.certs)
        ]
  monitoring _ _ _ _ prop = prop
