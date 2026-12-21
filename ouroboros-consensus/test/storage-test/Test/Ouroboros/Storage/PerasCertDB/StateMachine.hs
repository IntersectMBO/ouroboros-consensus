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

import qualified Control.Concurrent as Concurrent
import qualified Control.Exception as Exception
import Control.Monad (join, void, when)
import Control.Monad.State
import Control.Tracer (nullTracer)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Containers.NonEmpty (HasNonEmpty (..))
import Data.Function ((&))
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe.Strict (StrictMaybe (..))
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NESet
import Data.Word (Word64, Word8)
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
import Ouroboros.Consensus.Peras.Weight (PerasWeightSnapshot, mkPerasWeightSnapshot)
import qualified Ouroboros.Consensus.Storage.PerasCertDB as PerasCertDB
import Ouroboros.Consensus.Storage.PerasCertDB.API
  ( AddPerasCertResult (..)
  , PerasCertDB
  )
import qualified Ouroboros.Consensus.Storage.PerasCertDB.Impl as PerasCertDBImpl
import qualified Ouroboros.Consensus.Storage.PerasCertDB.RoundSet as RoundSet
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Consensus.Util.Orphans ()
import Ouroboros.Consensus.Util.STM
import System.FS.API (HasFS (..), SomeHasFS (..), mkFsPath)
import System.FS.API.Lazy (AllowExisting (..), OpenMode (..), hGetAll, hPutAll, withFile)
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
    , testProperty "historical round intervals match Set" prop_roundSetMatchesSet
    , testProperty "historical interval insertion and boundaries" $ once prop_roundSetBoundaries
    , testProperty "certificate state round invariant" $ once prop_certDbInvariant
    , testProperty "certificate state invariant is checked on writes" $
        once $
          ioProperty prop_certDbInvariantChecked
    , testProperty "bounded certificate queries" $ once $ ioProperty prop_boundedQueries
    , testProperty "cached certificates do not cause disk reads" $
        once $
          ioProperty prop_cachedCertAvoidsDiskReads
    , testProperty "garbage-collected certificates remain available from disk" $
        once $
          ioProperty prop_garbageCollectedCertAvailable
    , testProperty "temporarily missing historical certificate remains indexed" $
        once $
          ioProperty prop_temporarilyMissing
    , testProperty "bounded query ordering across cache and disk" $
        once $
          ioProperty prop_queryBoundaries
    , testProperty "GC retries failed writes without losing certificates" $
        once $
          ioProperty prop_gcRetriesFailedWrite
    , testProperty "delayed initial write does not overwrite GC retry" $
        once $
          ioProperty prop_gcAndDelayedWrite
    , testProperty "GC retains a certificate while its write is in progress" $
        once $
          ioProperty prop_gcDuringWrite
    , testProperty "reopening restores persisted certificates in the model" $
        once $
          ioProperty prop_modelReopen
    , testProperty "reopening ignores non-certificate filenames" $
        once $
          ioProperty prop_reopenIgnoresOtherFiles
    , testProperty "reopening recovers the latest valid certificate after corruption" $
        once $
          ioProperty prop_reopenLatestValid
    , testProperty "interrupted write is not exposed after reopening" $
        once $
          ioProperty prop_reopenInterruptedWrite
    , testProperty "reopening keeps older certificates beyond the cache limit" $
        once $
          ioProperty prop_reopenCacheLimit
    , testProperty "diffusion continues past unreadable certificates" $
        once $
          ioProperty prop_boundedUnreadable
    ]

perasTestParams :: PerasParams TestBlock
perasTestParams = defaultPerasParams

-- Compare insertion, union, membership and bounded queries with Data.Set.
prop_roundSetMatchesSet :: [Word8] -> [Word8] -> Word8 -> NonNegative Int -> Property
prop_roundSetMatchesSet xs ys boundary (NonNegative requested) =
  let convert = map (PerasRoundNo . fromIntegral)
      left = RoundSet.fromList (convert xs)
      right = RoundSet.fromList (convert ys)
      expected = Set.fromList (convert (xs <> ys))
      combined = left <> right
      start = PerasRoundNo (fromIntegral boundary)
      limit = requested `mod` 30
      numbers = map unPerasRoundNo (Set.toAscList expected)
      runs = case numbers of
        [] -> 0
        _ -> 1 + length [() | (a, b) <- zip numbers (drop 1 numbers), a + 1 /= b]
   in conjoin
        [ RoundSet.toSet combined === expected
        , RoundSet.intervalCount combined === runs
        , RoundSet.member start combined === Set.member start expected
        , RoundSet.takeAfter start limit combined
            === take limit (Set.toAscList (snd $ Set.split start expected))
        ]

-- Fill gaps at the newest interval and exercise zero and maximum round values.
prop_roundSetBoundaries :: Property
prop_roundSetBoundaries =
  let rounds = RoundSet.fromList (map PerasRoundNo [1, 2, 25, 27, 24, 26])
      edges = RoundSet.fromList (map PerasRoundNo [0, maxBound - 1, maxBound])
   in conjoin
        [ RoundSet.intervalCount rounds === 2
        , RoundSet.toSet rounds === Set.fromList (map PerasRoundNo [1, 2, 24, 25, 26, 27])
        , RoundSet.intervalCount edges === 2
        , RoundSet.takeAfter (PerasRoundNo (maxBound - 2)) 5 edges
            === map PerasRoundNo [maxBound - 1, maxBound]
        , RoundSet.takeAfter (PerasRoundNo maxBound) 5 edges === []
        , RoundSet.takeAfter (PerasRoundNo 0) 0 rounds === []
        ]

certDbState ::
  [Word64] -> [Word64] -> [Word64] -> WithFingerprint (PerasCertDBImpl.PerasCertDbState TestBlock)
certDbState volatile pending historical =
  WithFingerprint
    PerasCertDBImpl.PerasCertDbState
      { PerasCertDBImpl.pcdsCerts = certMap volatile
      , PerasCertDBImpl.pcdsPendingCerts = certMap pending
      , PerasCertDBImpl.pcdsHistoricalRounds = RoundSet.fromList (map PerasRoundNo historical)
      , PerasCertDBImpl.pcdsLatestCertSeen = SNothing
      }
    (Fingerprint 0)
 where
  certMap = Map.fromList . map (\r -> (PerasRoundNo r, boundedTestCert r))

-- Exhaust the membership combinations, including allowed cache/disk overlap.
prop_certDbInvariant :: Property
prop_certDbInvariant =
  conjoin
    [ counterexample (show (volatile, pending, historical)) $
        PerasCertDBImpl.invariantForPerasCertDbState (certDbState volatile pending historical) === expected
    | (volatile, pending, historical, expected) <-
        [ ([], [], [], Nothing)
        , ([1], [], [], Nothing)
        , ([], [1], [], Nothing)
        , ([], [], [1], Nothing)
        , ([1], [], [1], Nothing)
        , ([1], [1], [], Just "Volatile and pending certificate rounds overlap")
        , ([], [1], [1], Just "Pending and historical certificate rounds overlap")
        , ([1], [1], [1], Just "Volatile and pending certificate rounds overlap")
        , ([1], [2], [1, 3], Nothing)
        ]
    ]

-- Verify the build actually checks the installed TVar invariant on updates.
prop_certDbInvariantChecked :: IO Property
prop_certDbInvariantChecked = do
  var <- newTVarWithInvariantIO PerasCertDBImpl.invariantForPerasCertDbState (certDbState [1] [] [])
  result <-
    Exception.try @Exception.SomeException $
      atomically $
        writeTVar var (certDbState [1] [1] [])
  actualState <- readTVarIO var
  pure $
    conjoin
      [ counterexample "TVar update must report the invariant violation" $
          case result of
            Left err -> "Volatile and pending certificate rounds overlap" `isInfixOf` show err
            Right () -> False
      , counterexample "the rejected update must leave the previous state intact" $
          PerasCertDBImpl.invariantForPerasCertDbState actualState === Nothing
      ]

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

-- Reopening ignores similarly named files, without losing a valid certificate.
prop_reopenIgnoresOtherFiles :: IO Property
prop_reopenIgnoresOtherFiles = do
  hasFS <- simHasFS' MockFS.empty
  let args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS)
  db <- PerasCertDB.createDB args
  _ <- join $ atomically $ PerasCertDB.addCert db (boundedTestCert 1)
  original <- withFile hasFS (mkFsPath ["1.cert"]) ReadMode (hGetAll hasFS)
  mapM_
    ( \name -> withFile hasFS (mkFsPath [name]) (AppendMode AllowExisting) $ \h -> void $ hPutAll hasFS h original
    )
    ["01.cert", "2.cert.tmp"]
  reopened <- PerasCertDB.createDB args
  (ids, actions) <-
    atomically $
      (,)
        <$> PerasCertDB.getCertIds reopened
        <*> PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) maxBound
  values <- traverse id actions
  pure $
    conjoin
      [ counterexample "only the canonical certificate is indexed" $ ids === Set.singleton (PerasRoundNo 1)
      , counterexample "the valid certificate remains readable" $
          values === Map.singleton (PerasRoundNo 1) (Just (boundedTestCert 1))
      ]

-- A corrupt newest file does not hide the previous certificate on restart.
prop_reopenLatestValid :: IO Property
prop_reopenLatestValid = do
  hasFS <- simHasFS' MockFS.empty
  let args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS)
      previous = (boundedTestCert 2){getArrivalTime = RelativeTime 42}
  db <- PerasCertDB.createDB args
  mapM_ (join . atomically . PerasCertDB.addCert db) [boundedTestCert 1, previous, boundedTestCert 3]
  withFile hasFS (mkFsPath ["3.cert"]) (AppendMode AllowExisting) $ \h -> do
    hTruncate hasFS h 0
    void $ hPutAll hasFS h (BSL.pack [255])
  reopened <- PerasCertDB.createDB args
  (latest, actions) <-
    atomically $
      (,)
        <$> PerasCertDB.getLatestCertSeen reopened
        <*> PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) maxBound
  values <- traverse id actions
  pure $
    conjoin
      [ counterexample "the latest valid certificate retains its arrival time" $ latest === Just previous
      , counterexample "the previous certificate remains queryable" $
          Map.lookup (PerasRoundNo 2) values === Just (Just previous)
      , counterexample "the corrupt newest certificate is skipped" $ Map.notMember (PerasRoundNo 3) values
      ]

-- A failed partial write remains in memory but must not survive as a valid file.
prop_reopenInterruptedWrite :: IO Property
prop_reopenInterruptedWrite = do
  rawFS <- simHasFS' MockFS.empty
  let args fs = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS fs)
  db <- PerasCertDB.createDB (args rawFS)
  _ <- join $ atomically $ PerasCertDB.addCert db (boundedTestCert 1)
  let interruptedFS =
        rawFS
          { hPutSome = \h bytes -> do
              _ <- hPutSome rawFS h (BS.take 1 bytes)
              removeFile rawFS (mkFsPath ["injected-interrupted-write"])
              pure 0
          }
  interrupted <- PerasCertDB.createDB (args interruptedFS)
  result <- join $ atomically $ PerasCertDB.addCert interrupted (boundedTestCert 2)
  pending <- atomically $ PerasCertDB.getCertsAfter interrupted (PerasRoundNo 1) 1
  pendingValues <- traverse id pending
  reopened <- PerasCertDB.createDB (args rawFS)
  ids <- atomically $ PerasCertDB.getCertIds reopened
  actions <- atomically $ PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) maxBound
  values <- traverse id actions
  pure $
    conjoin
      [ counterexample "the accepted certificate remains readable in memory" $
          result === AddedPerasCertToDB
            .&&. pendingValues === Map.singleton (PerasRoundNo 2) (Just (boundedTestCert 2))
      , counterexample "the incomplete file is not indexed on reopen" $ Set.notMember (PerasRoundNo 2) ids
      , counterexample "the previous complete certificate remains readable" $
          Map.lookup (PerasRoundNo 1) values === Just (Just (boundedTestCert 1))
      , counterexample "the incomplete certificate is not queryable" $ Map.notMember (PerasRoundNo 2) values
      ]

-- Reopening caches only the newest certificates; older ones remain on disk.
prop_reopenCacheLimit :: IO Property
prop_reopenCacheLimit = do
  hasFS <- simHasFS' MockFS.empty
  let args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS)
      newest = 1441
  db <- PerasCertDB.createDB args
  mapM_ (join . atomically . PerasCertDB.addCert db . boundedTestCert) [1 .. newest]
  reopened <- PerasCertDB.createDB args
  oldAction <- atomically $ PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) 1
  newestAction <- atomically $ PerasCertDB.getCertsAfter reopened (PerasRoundNo (newest - 1)) 1
  oldBefore <- traverse id oldAction
  removeFile hasFS (mkFsPath ["1.cert"])
  removeFile hasFS (mkFsPath [show newest <> ".cert"])
  oldAfter <- traverse id oldAction
  newestAfter <- traverse id newestAction
  pure $
    conjoin
      [ counterexample "the oldest certificate is initially readable" $
          oldBefore === Map.singleton (PerasRoundNo 1) (Just (boundedTestCert 1))
      , counterexample "the oldest certificate is read from disk" $
          oldAfter === Map.singleton (PerasRoundNo 1) Nothing
      , counterexample "the newest certificate is read from cache" $
          newestAfter === Map.singleton (PerasRoundNo newest) (Just (boundedTestCert newest))
      ]

-- Reopening restores persisted rounds even after their volatile copies are GC'd.
prop_modelReopen :: IO Property
prop_modelReopen = do
  hasFS <- simHasFS' MockFS.empty
  let args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS)
      cert = boundedTestCert 1
      duplicate = cert{getArrivalTime = RelativeTime 42}
      model =
        Model.reopenDB $
          Model.garbageCollect (SlotNo 1) $
            snd $
              Model.addCert (Model.openDB Model.initModel) cert
      (expected, _) = Model.addCert model duplicate
  db <- PerasCertDB.createDB args
  _ <- join $ atomically $ PerasCertDB.addCert db cert
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  reopened <- PerasCertDB.createDB args
  actual <- join $ atomically $ PerasCertDB.addCert reopened duplicate
  snapshot <- atomically $ forgetFingerprint <$> PerasCertDB.getWeightSnapshot reopened
  pure $
    conjoin
      [ counterexample "the model and database reject the stored round" $
          actual === expected .&&. actual === PerasCertAlreadyInDB
      , counterexample "the model restores the persisted certificate weight" $
          snapshot === Model.getWeightSnapshot model
      ]

-- A failed retry must retain the certificate until a later GC can persist it.
prop_gcRetriesFailedWrite :: IO Property
prop_gcRetriesFailedWrite = do
  rawFS <- simHasFS' MockFS.empty
  failing <- newIORef True
  attempts <- newIORef (0 :: Int)
  let fs =
        rawFS
          { hPutSome = \h bytes -> do
              modifyIORef' attempts (+ 1)
              shouldFail <- readIORef failing
              if shouldFail
                then removeFile rawFS (mkFsPath ["forced-error"]) >> pure 0
                else hPutSome rawFS h bytes
          }
      args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS fs)
      cert = boundedTestCert 1
  db <- PerasCertDB.createDB args
  _ <- join $ atomically $ PerasCertDB.addCert db cert
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  failedAttempts <- readIORef attempts
  (ids, actions, snapshot) <-
    atomically $
      (,,)
        <$> PerasCertDB.getCertIds db
        <*> PerasCertDB.getCertsAfter db (PerasRoundNo 0) 1
        <*> (forgetFingerprint <$> PerasCertDB.getWeightSnapshot db)
  retained <- traverse id actions
  memberPending <- atomically $ PerasCertDB.getCertIdMember db
  writeIORef failing False
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  successfulAttempts <- readIORef attempts
  reopened <- PerasCertDB.createDB args
  reopenedActions <- atomically $ PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) 1
  recovered <- traverse id reopenedActions
  pure $
    conjoin
      [ counterexample "initial write and GC retry were attempted" $ failedAttempts >= 2
      , counterexample "failed write remains indexed" $ Set.member (PerasRoundNo 1) ids
      , counterexample "membership includes pending rounds" $ memberPending (PerasRoundNo 1)
      , counterexample "failed write remains queryable" $
          retained === Map.singleton (PerasRoundNo 1) (Just cert)
      , counterexample "GC removes its chain-selection weight" $ snapshot === mkPerasWeightSnapshot []
      , counterexample "later GC retries the write" $ successfulAttempts > failedAttempts
      , counterexample "successful retry survives reopening" $
          recovered === Map.singleton (PerasRoundNo 1) (Just cert)
      ]

-- If GC writes first, the delayed original write must not write the file again.
prop_gcAndDelayedWrite :: IO Property
prop_gcAndDelayedWrite = do
  rawFS <- simHasFS' MockFS.empty
  writes <- newIORef (0 :: Int)
  let fs = rawFS{hPutSome = \h bytes -> modifyIORef' writes (+ 1) >> hPutSome rawFS h bytes}
      args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS fs)
      cert = boundedTestCert 1
  db <- PerasCertDB.createDB args
  originalWrite <- atomically $ PerasCertDB.addCert db cert
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  writesAfterGC <- readIORef writes
  result <- originalWrite
  writesAfterOriginal <- readIORef writes
  duplicate <- join $ atomically $ PerasCertDB.addCert db cert{getArrivalTime = RelativeTime 42}
  reopened <- PerasCertDB.createDB args
  actions <- atomically $ PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) 1
  recovered <- traverse id actions
  pure $
    conjoin
      [ counterexample "GC writes the pending certificate" $ writesAfterGC > 0
      , counterexample "the original add still succeeds" $ result === AddedPerasCertToDB
      , counterexample "the delayed writer does not rewrite it" $ writesAfterOriginal === writesAfterGC
      , counterexample "a stored round cannot be replaced after GC" $ duplicate === PerasCertAlreadyInDB
      , counterexample "the certificate survives reopening" $
          recovered === Map.singleton (PerasRoundNo 1) (Just cert)
      ]

-- A certificate remains readable while its initial disk write is paused at GC.
prop_gcDuringWrite :: IO Property
prop_gcDuringWrite = do
  rawFS <- simHasFS' MockFS.empty
  writing <- Concurrent.newEmptyMVar
  resume <- Concurrent.newEmptyMVar
  writerDone <- Concurrent.newEmptyMVar
  gcDone <- Concurrent.newEmptyMVar
  firstWrite <- newIORef True
  let fs =
        rawFS
          { hPutSome = \h bytes -> do
              first <- atomicModifyIORef' firstWrite (\b -> (False, b))
              when first $ Concurrent.putMVar writing () >> Concurrent.takeMVar resume
              hPutSome rawFS h bytes
          }
      args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS fs)
      cert = boundedTestCert 1
  db <- PerasCertDB.createDB args
  writeAction <- atomically $ PerasCertDB.addCert db cert
  _ <- Concurrent.forkFinally writeAction (Concurrent.putMVar writerDone)
  Concurrent.takeMVar writing
  gcAction <- atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  actions <- atomically $ PerasCertDB.getCertsAfter db (PerasRoundNo 0) 1
  during <- traverse id actions
  _ <- Concurrent.forkFinally gcAction (Concurrent.putMVar gcDone)
  Concurrent.putMVar resume ()
  writerResult <- Concurrent.takeMVar writerDone
  gcResult <- Concurrent.takeMVar gcDone
  reopened <- PerasCertDB.createDB args
  reopenedActions <- atomically $ PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) 1
  recovered <- traverse id reopenedActions
  pure $
    conjoin
      [ counterexample "pending certificate stays available during the write" $
          during === Map.singleton (PerasRoundNo 1) (Just cert)
      , counterexample "initial write succeeds" $ either (const False) (== AddedPerasCertToDB) writerResult
      , counterexample "GC retry completes" $ either (const False) (const True) gcResult
      , counterexample "certificate survives reopening" $
          recovered === Map.singleton (PerasRoundNo 1) (Just cert)
      ]

-- Make certificates historical by evicting them from the volatile cache.
withHistoricalDb :: (HasFS IO MockFS.HandleMock -> PerasCertDB IO TestBlock -> IO a) -> IO a
withHistoricalDb action = do
  hasFS <- simHasFS' MockFS.empty
  db <-
    PerasCertDB.createDB (PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS))
  mapM_ (join . atomically . PerasCertDB.addCert db . boundedTestCert) [1, 2, 3]
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  action hasFS db

-- An evicted certificate is still returned from disk, including after reopening.
prop_garbageCollectedCertAvailable :: IO Property
prop_garbageCollectedCertAvailable = do
  hasFS <- simHasFS' MockFS.empty
  let args = PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS hasFS)
      weight = perasWeight perasTestParams
      mkCert roundNo slot =
        WithArrivalTime (RelativeTime 0) $
          ValidatedPerasCert
            { vpcCert =
                MockPerasCert
                  (PerasRoundNo roundNo)
                  (BlockPoint (SlotNo slot) (TestHash (roundNo NE.:| [])))
                  (NESet.singleton (PerasSeatIndex 1))
            , vpcCertBoost = weight
            }
      oldCert = mkCert 1 1
      retainedCert = mkCert 2 2
  db <- PerasCertDB.createDB args
  mapM_ (join . atomically . PerasCertDB.addCert db) [oldCert, retainedCert]
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 2)
  (snapshot, ids, actions) <-
    atomically $
      (,,)
        <$> (forgetFingerprint <$> PerasCertDB.getWeightSnapshot db)
        <*> PerasCertDB.getCertIds db
        <*> PerasCertDB.getCertsAfter db (PerasRoundNo 0) 2
  results <- traverse id actions
  reopened <- PerasCertDB.createDB args
  reopenedActions <- atomically $ PerasCertDB.getCertsAfter reopened (PerasRoundNo 0) 2
  reopenedResults <- traverse id reopenedActions
  pure $
    conjoin
      [ counterexample "only the newer weight remains volatile" $
          snapshot === mkPerasWeightSnapshot [(getPerasCertPoint retainedCert, weight)]
      , counterexample "the historical round remains indexed" $ Set.member (PerasRoundNo 1) ids
      , counterexample "both certificates remain queryable after GC" $
          results === Map.fromList [(PerasRoundNo 1, Just oldCert), (PerasRoundNo 2, Just retainedCert)]
      , counterexample "the old certificate survives reopening" $
          Map.lookup (PerasRoundNo 1) reopenedResults === Just (Just oldCert)
      ]

-- A transiently missing file stays indexed and can be read on a later attempt.
prop_temporarilyMissing :: IO Property
prop_temporarilyMissing = withHistoricalDb $ \hasFS db -> do
  actions <- atomically $ PerasCertDB.getCertsAfter db (PerasRoundNo 1) 1
  renameFile hasFS (mkFsPath ["2.cert"]) (mkFsPath ["2.tmp"])
  unavailable <- sequence (Map.lookup (PerasRoundNo 2) actions)
  ids <- atomically $ PerasCertDB.getCertIds db
  renameFile hasFS (mkFsPath ["2.tmp"]) (mkFsPath ["2.cert"])
  retryActions <- atomically $ PerasCertDB.getCertsAfter db (PerasRoundNo 1) 1
  recovered <- sequence (Map.lookup (PerasRoundNo 2) retryActions)
  pure $
    conjoin
      [ counterexample "missing file is skipped" $ unavailable === Just Nothing
      , counterexample "missing round stays indexed" $ Set.member (PerasRoundNo 2) ids
      , counterexample "later query can read the restored file" $
          recovered === Just (Just (boundedTestCert 2))
      ]

-- The limit and exclusive boundary apply across historical and cached rounds.
prop_queryBoundaries :: IO Property
prop_queryBoundaries = withHistoricalDb $ \_ db -> do
  _ <- join $ atomically $ PerasCertDB.addCert db (boundedTestCert 5)
  first <- atomically $ PerasCertDB.getCertsAfter db (PerasRoundNo 0) 2
  next <- atomically $ PerasCertDB.getCertsAfter db (PerasRoundNo 2) 2
  pastEnd <- atomically $ PerasCertDB.getCertsAfter db (PerasRoundNo maxBound) 2
  firstValues <- traverse id first
  nextValues <- traverse id next
  pure $
    conjoin
      [ counterexample "first page is ordered and excludes its lower boundary" $
          firstValues === Map.fromList [(PerasRoundNo r, Just (boundedTestCert r)) | r <- [1, 2]]
      , counterexample "next page combines historical and cached certificates" $
          nextValues === Map.fromList [(PerasRoundNo r, Just (boundedTestCert r)) | r <- [3, 5]]
      , counterexample "query past the last round is empty" $ Map.null pastEnd
      ]

prop_boundedQueries :: IO Property
prop_boundedQueries = do
  db <- boundedTestDB
  let query roundNo limit = Map.keys <$> atomically (PerasCertDB.getCertsAfter db (PerasRoundNo roundNo) limit)
  zero <- query 0 0
  two <- query 0 2
  afterTwo <- query 2 2
  huge <- query 0 maxBound
  memberBeforeGC <- atomically $ PerasCertDB.getCertIdMember db
  join $ atomically $ PerasCertDB.garbageCollect db (SlotNo 1)
  memberAfterGC <- atomically $ PerasCertDB.getCertIdMember db
  pure $
    conjoin
      [ counterexample "zero bound" $ zero === []
      , counterexample "first two rounds" $ two === map PerasRoundNo [1, 2]
      , counterexample "strictly after the requested round" $ afterTwo === map PerasRoundNo [3, 4]
      , counterexample "large Word64 bound" $ huge === map PerasRoundNo [1, 2, 3, 4]
      , counterexample "membership agrees across volatile and historical storage" $
          map memberBeforeGC (map PerasRoundNo [0 .. 5]) === [False, True, True, True, True, False]
            .&&. map memberAfterGC (map PerasRoundNo [0 .. 5]) === [False, True, True, True, True, False]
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
  db <-
    PerasCertDB.createDB
      (PerasCertDB.PerasCertDbArgs nullTracer TestBlockCodecConfig (SomeHasFS countedFS))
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
