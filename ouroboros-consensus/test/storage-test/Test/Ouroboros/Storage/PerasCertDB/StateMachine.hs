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
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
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
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.API (ObjectPoolReader (..))
import Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.ObjectPool.PerasCert
  ( makeTestPerasCertPoolReaderFromCertDB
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
import System.FS.API (HasFS (..), SomeHasFS (..), mkFsPath)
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
    , testProperty "bounded certificate queries" $ once $ ioProperty prop_boundedQueries
    , testProperty "cached certificates do not cause disk reads" $ once $ ioProperty prop_cachedCertAvoidsDiskReads
    , testProperty "diffusion continues past unreadable certificates" $
        once $
          ioProperty prop_boundedUnreadable
    ]

perasTestParams :: PerasParams TestBlock
perasTestParams = defaultPerasParams

boundedTestCert :: Word64 -> WithArrivalTime (ValidatedPerasCert TestBlock)
boundedTestCert r =
  WithArrivalTime (RelativeTime 0) $
    ValidatedPerasCert
      { vpcCert = MockPerasCert (PerasRoundNo r) GenesisPoint (NESet.singleton (PerasSeatIndex 1))
      , vpcCertBoost = perasWeight perasTestParams
      }

boundedTestDB :: IO (PerasCertDB IO TestBlock)
boundedTestDB = do
  hasFS <- simHasFS' MockFS.empty
  db <-
    PerasCertDB.createDB (PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS))
  mapM_ (join . atomically . PerasCertDB.addCert db . boundedTestCert) [1, 2, 3, 4]
  pure db

prop_boundedQueries :: IO Property
prop_boundedQueries = do
  db <- boundedTestDB
  let query roundNo limit = Map.keys <$> atomically (PerasCertDB.getCertsAfter db (PerasRoundNo roundNo) limit)
  zero <- query 0 0
  two <- query 0 2
  afterTwo <- query 2 2
  huge <- query 0 maxBound
  pure $
    conjoin
      [ counterexample "zero bound" $ zero === []
      , counterexample "first two rounds" $ two === map PerasRoundNo [1, 2]
      , counterexample "strictly after the requested round" $ afterTwo === map PerasRoundNo [3, 4]
      , counterexample "large Word64 bound" $ huge === map PerasRoundNo [1, 2, 3, 4]
      ]

prop_cachedCertAvoidsDiskReads :: IO Property
prop_cachedCertAvoidsDiskReads = do
  rawFS <- simHasFS' MockFS.empty
  opened <- newIORef []
  let countedFS =
        rawFS
          { hOpen = \path mode -> do
              modifyIORef' opened (path :)
              hOpen rawFS path mode
          }
  db <- PerasCertDB.createDB (PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS countedFS))
  mapM_ (join . atomically . PerasCertDB.addCert db . boundedTestCert) [1, 2]
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  mapM_ (join . atomically . PerasCertDB.addCert db . boundedTestCert) [3, 4]
  writeIORef opened []
  actions <- atomically $ PerasCertDB.getCertsAfter db (PerasRoundNo 0) 3
  beforeReads <- readIORef opened
  values <- traverse id actions
  afterReads <- readIORef opened
  pure $
    conjoin
      [ counterexample "building the query must not open files" $ beforeReads === []
      , counterexample "only the selected historical certificates are read" $
          Set.fromList afterReads === Set.fromList (map (mkFsPath . (: [])) ["1.cert", "2.cert"])
      , counterexample "each selected historical file is opened once" $ length afterReads === 2
      , counterexample "the bounded results include the cached certificate" $
          values === Map.fromList [(PerasRoundNo r, Just (boundedTestCert r)) | r <- [1, 2, 3]]
      ]

prop_boundedUnreadable :: IO Property
prop_boundedUnreadable = do
  db <- boundedTestDB
  let failingDb =
        db
          { PerasCertDB.getCertsAfter = \roundNo limit ->
              Map.adjust (const (pure Nothing)) (PerasRoundNo 1)
                <$> PerasCertDB.getCertsAfter db roundNo limit
          }
      reader = makeTestPerasCertPoolReaderFromCertDB failingDb
  result <- atomically (oprObjectsAfter reader (PerasRoundNo 0) 2) >>= maybe (pure Map.empty) id
  pure $ Map.keys result === map PerasRoundNo [2, 3]

prop_qd :: Actions Model -> Property
prop_qd actions = QC.monadic f $ property () <$ runActions actions
 where
  f :: StateT (PerasCertDB IO TestBlock) IO Property -> Property
  f = ioProperty . flip evalStateT (error "unreachable")

newtype Model = Model (Model.Model TestBlock) deriving (Show, Generic)

instance StateModel Model where
  data Action Model a where
    OpenDB :: Action Model ()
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
    AddCert cert -> snd $ Model.addCert model cert
    GetWeightSnapshot -> model
    GetLatestCertSeen -> model
    GarbageCollect slotNo -> Model.garbageCollect slotNo model

  precondition (Model model) = \case
    OpenDB -> not model.open
    action ->
      model.open && case action of
        -- Do not add equivocating certificates.
        AddCert cert -> all p model.certs
         where
          -- We should reject equivocating certificates, that is, certificates
          -- for the same round but boosting different blocks.
          -- So we should enforce: round = round' => boostedBlock = boostedBlock'
          p cert' =
            getPerasCertRound cert /= getPerasCertRound cert'
              || getPerasCertPoint cert == getPerasCertPoint cert'
        GetWeightSnapshot -> True
        GetLatestCertSeen -> True
        GarbageCollect _slotNo -> True

deriving stock instance Show (Action Model a)
deriving stock instance Eq (Action Model a)

instance HasVariables (Action Model a) where
  getAllVariables _ = mempty

instance RunModel Model (StateT (PerasCertDB IO TestBlock) IO) where
  perform _ action _ = case action of
    OpenDB -> do
      hasFS <- lift $ simHasFS' MockFS.empty
      perasCertDB <-
        lift $
          PerasCertDB.createDB $
            PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS)
      put perasCertDB
    AddCert cert -> do
      perasCertDB <- get
      res <- lift $ join $ atomically $ PerasCertDB.addCert perasCertDB cert
      pure res
    GetWeightSnapshot -> do
      perasCertDB <- get
      lift $ atomically $ forgetFingerprint <$> PerasCertDB.getWeightSnapshot perasCertDB
    GetLatestCertSeen -> do
      perasCertDB <- get
      lift $ atomically $ PerasCertDB.getLatestCertSeen perasCertDB
    GarbageCollect slotNo -> do
      perasCertDB <- get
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
