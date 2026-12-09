{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -fno-worker-wrapper #-}
module Fixture where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Ledger.Keys (KeyHash (..), KeyRole (BlockIssuer))
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Monad (forM, forM_, replicateM, void)
import Control.Tracer (nullTracer)
import qualified Data.Foldable as F
import qualified Data.ByteString.Short as SBS
import Data.Bits (xor, shiftR)
import qualified Data.IntMap.NonEmpty as NIM
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort, isInfixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Map.NonEmpty as NM
import Data.Maybe.Strict (StrictMaybe (..))
import qualified Data.Sequence as S
import qualified Data.Sequence.NonEmpty as NS
import Data.Word (Word32,Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (exitSuccess)
import System.IO
import System.Mem (performMajorGC)
import System.Random (mkStdGen)
import Text.Printf
import qualified Baseline.Decision as Old
import Ouroboros.Consensus.Leios.Types
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client.Replies (validateLeiosBlock)
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision as D
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Jobs as J
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Kernel (OfferTimes (..))
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Runtime as R
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.RequestState as L
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace.Policy as A
import qualified Ouroboros.Consensus.MiniProtocol.LeiosFetch.Wait as W
import Ouroboros.Consensus.Util.IOLike
import Ouroboros.Network.PeerSelection.LedgerPeers.Type (IsBigLedgerPeer (..))

data CorePeer = CorePeer
  { prOfferVar :: StrictTVar IO (M.Map LeiosPoint D.PeerOffer)
  , prTimeVar :: StrictTVar IO (M.Map LeiosPoint OfferTimes)
  , oldOfferVar :: StrictTVar IO (M.Map LeiosPoint Old.PeerOffer)
  , oldRequestVar :: StrictTVar IO (S.Seq Old.LeiosFetchRequest)
  }

data UnfinishedLayout = OldestUnfinished | NewestUnfinished | InterleavedUnfinished
  deriving (Eq,Show)

data PendingState = PendingBody | PendingTransactions deriving (Eq,Show)
data OfferPolicy = KeepOffers | AbsentOffers | BodyOnlyOffers | ClosureOffers | BothOffers deriving (Eq,Show)

data MixedOptions = MixedOptions
  { unfinishedElections :: Maybe Int
  , unfinishedLayout :: UnfinishedLayout
  , offeringSources :: Maybe Int
  , steadyOldOffers :: Bool
  , electionStride :: Int
  , configuredHorizon :: Maybe (SlotNo,Word64)
  , pendingState :: PendingState
  , allOfferPolicy :: OfferPolicy
  , pendingOfferPolicy :: OfferPolicy
  , checkOnly :: Bool
  , basisBeforeExtra :: Bool
  }

defaultMixedOptions :: MixedOptions
defaultMixedOptions=MixedOptions Nothing InterleavedUnfinished Nothing False 1 Nothing PendingTransactions KeepOffers KeepOffers False False

parseOfferPolicy :: String -> OfferPolicy
parseOfferPolicy choice=case choice of
  "unchanged"->KeepOffers; "absent"->AbsentOffers; "body-only"->BodyOnlyOffers
  "closure"->ClosureOffers; "body-and-closure"->BothOffers
  _->error "offers must be unchanged, absent, body-only, closure or body-and-closure"

parseMixedOptions :: [String] -> MixedOptions
parseMixedOptions=go defaultMixedOptions
 where
  go spec []=spec
  go spec ("--unfinished":n:rest)=go spec{unfinishedElections=Just (read n)} rest
  go spec ("--unfinished-layout":layout:rest)=go spec{unfinishedLayout=case layout of
      "oldest"->OldestUnfinished; "newest"->NewestUnfinished; "interleaved"->InterleavedUnfinished
      _->error "unfinished layout must be oldest, newest or interleaved"} rest
  go spec ("--offering-sources":n:rest)=go spec{offeringSources=Just (read n)} rest
  go spec ("--old-offers":choice:rest)=go (case choice of
      "initial"->spec{steadyOldOffers=False,basisBeforeExtra=False}
      "steady-pruned"->spec{steadyOldOffers=True,basisBeforeExtra=False}
      "completed-before-extra"->spec{steadyOldOffers=False,basisBeforeExtra=True}
      _->error "old offers must be initial, steady-pruned or completed-before-extra") rest
  go spec ("--slot-stride":n:rest)=go spec{electionStride=read n} rest
  go spec ("--horizon":slot:window:rest)=go spec{configuredHorizon=Just (SlotNo (read slot),read window)} rest
  go spec ("--unfinished-state":state:rest)=go spec{pendingState=case state of
      "no-body"->PendingBody; "pending-txs"->PendingTransactions
      _->error "unfinished state must be no-body or pending-txs"} rest
  go spec ("--offers":policy:rest)=go spec{allOfferPolicy=parseOfferPolicy policy} rest
  go spec ("--unfinished-offers":policy:rest)=go spec{pendingOfferPolicy=parseOfferPolicy policy} rest
  go spec ("--check-only":rest)=go spec{checkOnly=True} rest
  go _ _=error "options: --unfinished N --unfinished-layout oldest|newest|interleaved --offering-sources K --old-offers initial|steady-pruned --slot-stride S --horizon CURRENT_SLOT WINDOW_SLOTS"

data Fixture = Fixture
  { runtime :: R.Runtime IO Int
  , saved :: R.RuntimeState IO Int
  , queues :: [(StrictTVar IO (S.Seq L.CommandKey), S.Seq L.CommandKey)]
  , current :: D.LeiosOutstanding Int
  , legacy :: Old.LeiosOutstanding Int
  , legacyNative :: Old.LeiosOutstanding Int
  , offers :: M.Map Int (M.Map LeiosPoint D.PeerOffer)
  , oldOffers :: M.Map Int (M.Map LeiosPoint Old.PeerOffer)
  , offerTimes :: D.ClosureOfferTimes Int
  , normalizeBaseCredit :: Bool
  , corePeers :: StrictTVar IO (M.Map Int CorePeer)
  , coreOutstanding :: StrictMVar IO (D.LeiosOutstanding Int)
  , baseOutstanding :: StrictMVar IO (Old.LeiosOutstanding Int)
  , baseReady :: StrictMVar IO ()
  , benchmarkHorizon :: Maybe (SlotNo,Word64)
  }

issuer :: KeyHash BlockIssuer
issuer = KeyHash (UnsafeHash (SBS.pack (replicate 28 0)))

issuerFor :: Int -> KeyHash BlockIssuer
issuerFor n = KeyHash (UnsafeHash (SBS.pack [fromIntegral (toInteger n `div` (256 ^ i)) | i <- [0..27 :: Int]]))

point :: Int -> Int -> LeiosPoint
point slot variant = MkLeiosPoint (SlotNo (fromIntegral slot)) $
  UnsafeHash (SBS.pack (fromIntegral variant : replicate 31 0))

txhash :: Int -> TxHash
txhash n = UnsafeHash (SBS.pack [fromIntegral (toInteger n `div` (256 ^ i)) | i <- [0..31 :: Int]])

txSizeTags :: [(String,Word32)]
txSizeTags=[("tx1024",1024),("tx4096",4096),("tx8192",8192),("tx10001",10001),("tx16000",16000),("tx16384",16384)]

referenceByteSize :: String -> Word32
referenceByteSize mode=case [bytes | (flag,bytes)<-txSizeTags, flag `isInfixOf` mode] of
  bytes:_->bytes
  []->case takeWhile (/='-') mode of "zero"->0; "overcredit"->300000; "invalid"->500001; _->20000

makeFixture :: Int -> Int -> Int -> Int -> String -> Int -> IO Fixture
makeFixture elections variants peerCount jobs mode stride = do
  if stride<=0 then error "slot stride must be positive" else pure ()
  let kind=takeWhile (/='-') mode
      density=case [d | d<-[128,32,8,2], ("dense"++show d) `isInfixOf` mode] of d:_->d; []->1
      slotFor e=1+((e-1) `div` density)*stride
  ready <- atomically W.newReadiness
  rt <- R.newRuntime defaultLeiosFetchStaticEnv ready (pure False)
  forM_ [0 .. peerCount-1] $ \peer -> do
    q <- uncheckedNewTVarM S.empty
    client <- atomically (R.openClient rt peer False q (pure Nothing))
    if kind `elem` ["saturated", "blocked"] then do
      forM_ (zip [0..] (replicate 13 20000 ++ [2144])) $ \(jid, bytes) -> do
        let sentinelRefs = if bytes > 16384
              then [(txhash (2*jid),10000),(txhash (2*jid+1),10000)]
              else [(txhash (2*jid),bytes)]
            job = J.MkLeiosJob (IS.fromList (take (length sentinelRefs) [2*jid..])) bytes (J.jobCommitmentOfTxs sentinelRefs)
            req = D.LeiosBlockTxsRequest (D.MkLeiosBlockTxsRequest (point 0 (peer+7)) (NIM.singleton jid job))
        result <- atomically (R.enqueueRequest client (Time 0) req)
        case result of
          Left e -> error (show e)
          Right key -> if kind == "blocked" then do
            sent <- atomically (R.commitRequest client key)
            if sent then atomically (R.observeSend client (Time 0)) else error "not sent"
            else pure ()
      if kind == "blocked" then atomically $ do
        st <- readTVar (R.runtimeFacts rt)
        let (st',_) = R.expireHeadsObserved (Time 100) (const True) st
        writeTVar (R.runtimeFacts rt) st'
        else pure ()
      else pure ()
  let sizedMode = [(flag,bytes) | (flag,bytes)<-txSizeTags, flag `isInfixOf` mode]
      txCap = case sizedMode of [] -> Nothing; ((flag,_):_) -> Just (if flag=="tx16000" then 16000 else 16384)
      jobBytes = referenceByteSize mode
      refs = [(txhash i,jobBytes) | i<-[0..jobs-1]]
      extraKnownRefBytes = if null sizedMode then 0 else 1024
      bodyCount = if density==1 then variants else elections*variants
      bodies = [mkEndorserBlock (refs ++ [(txhash (jobs+v+1),extraKnownRefBytes) | v>0 || density>1]) | v<-[0..bodyCount-1]]
      bodyMap = IM.fromList (zip [0..] bodies)
      limits = MkLeiosEbByteSizes 600000 maxBound 12000000
      mkPoint e v = MkLeiosPoint (SlotNo (fromIntegral (slotFor e))) (endorserBlockHash (bodyMap IM.! (if density==1 then v else (e-1)*variants+v)))
      pool = J.mkJobPool 20000 20000 (IM.fromList (zip [0..] refs))
      keys = [mkPoint e v | e <- [1..elections], v <- [0..variants-1]]
      focus = M.fromList [(ElectionId (SlotNo (fromIntegral (slotFor e))) (if density==1 then issuer else issuerFor e), pointEbHash (mkPoint e 0)) | e <- [1..elections]]
      state = if kind == "body" then D.NoBody else D.BodyAcquired (if kind == "completed" then J.emptyJobPool else pool)
      oldState = if kind == "body" then Old.NoBody else Old.BodyAcquired (if kind == "completed" then J.emptyJobPool else pool)
      out = (D.emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0))
        {D.ebState=M.fromList [(p,D.MkEbState SNothing state) | p<-keys], D.elFocus=M.map D.AnnouncedFocus focus}
      old = (Old.emptyLeiosOutstanding (mkStdGen 0) (SlotNo 0))
        {Old.ebState=M.fromList [(p,Old.MkEbState SNothing oldState) | p<-keys], Old.elFocus=focus,
         Old.requestedBytesSizePerPeer=if kind `elem` ["saturated","blocked"] then M.fromList [(p,262144) | p<-[0..peerCount-1]] else M.empty}
      nativePool = J.mkJobPool 65536 20000 (IM.fromList (zip [0..] refs))
      nativeState = if kind == "body" then Old.NoBody else Old.BodyAcquired (if kind == "completed" then J.emptyJobPool else nativePool)
      oldNative = old{Old.ebState=M.fromList [(p,Old.MkEbState SNothing nativeState) | p<-keys]}
      offered = if kind == "body" then D.OfferedBody 600000 else D.OfferedClosure
      oldOffered = if kind == "body" then Old.OfferedBody 600000 else Old.OfferedClosure
      each = if kind == "nooffers" then M.empty else M.fromList [(p,D.MkPeerOffer (SJust limits) offered) | p<-keys]
      oldEach = if kind == "nooffers" then M.empty else M.fromList [(p,Old.MkPeerOffer (SJust limits) oldOffered) | p<-keys]
      hasOffers p = not ("single" `isInfixOf` mode) || p==0
      offers = M.fromList [(p,if hasOffers p then each else M.empty) | p<-[0..peerCount-1]]
      oldOffers = M.fromList [(p,if hasOffers p then oldEach else M.empty) | p<-[0..peerCount-1]]
      mix n = let a=(n `xor` (n `shiftR` 30))*0xbf58476d1ce4e5b9
                  b=(a `xor` (a `shiftR` 27))*0x94d049bb133111eb
              in b `xor` (b `shiftR` 31) :: Word64
      offerTimes = if kind==mode || kind=="nooffers" then M.empty else M.fromList
        [(peer,M.fromList [(mkPoint e v, Time (fromIntegral (mix (fromIntegral (e*101+v*7+peer*1759)) `mod` 1000000)/1000000))
                           | e<-[1..elections],v<-[0..variants-1]]) | peer<-[0..peerCount-1], hasOffers peer]
  forM_ bodies $ \body -> case txCap of
    Just cap | any ((>cap) . snd) (endorserBlockReferences body) ->
      error "fixture rejected by explicit hypothetical per-reference maxTxSize check"
    _ -> pure ()
  forM_ (zip [0..] bodies) $ \(v,body) -> case validateLeiosBlock
      (D.MkLeiosBlockRequest (mkPoint (if density==1 then 1 else v `div` variants+1) (if density==1 then v else v `mod` variants)) (encodeEndorserBlockSize body) limits) (serialiseEndorserBlock body) of
    Left err -> error ("fixture rejected by production validation: "++show err)
    Right _ -> pure ()
  hPutStrLn stderr ("validated_fixture,"++mode++",input_refs="++show jobs++",ref_bytes="++show jobBytes++",explicit_tx_cap="++show txCap++",elections_per_slot="++show density++",body_count="++show (length bodies)++",first_body_bytes="++show (map encodeEndorserBlockSize (take 4 bodies))++",closure_bytes="++show (jobs*fromIntegral jobBytes::Int)++",first_variant_ref_counts="++show (map (length . endorserBlockReferences) (take 4 bodies))++",first_variant_closure_bytes="++show (map (sum . map (toInteger . snd) . endorserBlockReferences) (take 4 bodies))++",pr_jobs="++show (IM.size (J.jobMultiplicities pool))++",native_base_jobs="++show (IM.size (J.jobMultiplicities nativePool)))
  -- Materialize fixture maps, values and the shared immutable pool outside timing.
  _ <- evaluate (length (show pool))
  _ <- evaluate (length (show nativePool))
  _ <- evaluate (M.foldlWithKey' (\n p _ -> pointSlotNo p `seq` n+1) 0 (D.ebState out))
  _ <- evaluate (M.foldlWithKey' (\n p _ -> pointSlotNo p `seq` n+1) 0 (Old.ebState old))
  _ <- evaluate (M.foldlWithKey' (\n p _ -> pointSlotNo p `seq` n+1) 0 (Old.ebState oldNative))
  _ <- evaluate (M.foldlWithKey' (\n k v -> k `seq` v `seq` n+1) 0 focus)
  _ <- evaluate (M.foldl' (\n ps -> M.foldl' (\n' p -> p `seq` n'+1) n ps) 0 offers)
  _ <- evaluate (M.foldl' (\n ps -> M.foldl' (\n' p -> p `seq` n'+1) n ps) 0 oldOffers)
  _ <- evaluate (M.foldl' (\n ps -> M.foldl' (\n' t -> t `seq` n'+1) n ps) 0 offerTimes)
  initial <- atomically (readTVar (R.runtimeFacts rt))
  qs <- forM (M.elems (R.sessions initial)) $ \session -> do
    q <- atomically (readTVar (R.queued session))
    pure (R.queued session,q)
  peerVars <- forM [0..peerCount-1] $ \peer -> do
    let theseTimes=M.map (\at->if kind=="body" then OfferTimes (Just at) Nothing else OfferTimes Nothing (Just at)) (M.findWithDefault M.empty peer offerTimes)
    _ <- evaluate (M.foldl' (\n t->bodyOfferTime t `seq` closureOfferTime t `seq` n+1) (0::Int) theseTimes)
    a <- uncheckedNewTVarM (offers M.! peer)
    b <- uncheckedNewTVarM theseTimes
    c <- uncheckedNewTVarM (oldOffers M.! peer)
    d <- uncheckedNewTVarM S.empty
    pure (peer,CorePeer a b c d)
  peersVar <- uncheckedNewTVarM (M.fromList peerVars)
  outstandingVar <- uncheckedNewMVar out
  baseVar <- uncheckedNewMVar old
  readyVar <- uncheckedNewMVar ()
  pure (Fixture rt initial qs out old oldNative offers oldOffers offerTimes True peersVar outstandingVar baseVar readyVar Nothing)

-- Snapshot preparation only: completed acquisitions retain focus and point
-- entries. The same unfinished election mask applies to retained variants.
prepareMixed :: Int -> Int -> Int -> String -> MixedOptions -> Fixture -> IO Fixture
prepareMixed elections peers inputRefs mode spec f = do
  let wanted=unfinishedElections spec
      sources=fromMaybe peers (offeringSources spec)
      unfinished e=case wanted of
        Nothing->True
        Just count->case unfinishedLayout spec of
          OldestUnfinished->e<=count
          NewestUnfinished->e>elections-count
          InterleavedUnfinished->e*count `div` elections > (e-1)*count `div` elections
      pointUnfinished p=unfinished (1+(fromIntegral (unSlotNo (pointSlotNo p))-1) `div` electionStride spec)
      maskD p state@(D.MkEbState onset _)
        | wanted==Nothing=state
        | pointUnfinished p=case pendingState spec of PendingBody->D.MkEbState onset D.NoBody; PendingTransactions->state
        | otherwise=D.MkEbState onset (D.BodyAcquired J.emptyJobPool)
      maskOld p state@(Old.MkEbState onset _)
        | wanted==Nothing=state
        | pointUnfinished p=case pendingState spec of PendingBody->Old.MkEbState onset Old.NoBody; PendingTransactions->state
        | otherwise=Old.MkEbState onset (Old.BodyAcquired J.emptyJobPool)
      onlySources=M.mapWithKey (\peer values->if peer<sources then values else M.empty)
      policyFor point=if wanted/=Nothing && pointUnfinished point && pendingOfferPolicy spec/=KeepOffers
        then pendingOfferPolicy spec else allOfferPolicy spec
      changedPolicies=allOfferPolicy spec/=KeepOffers || pendingOfferPolicy spec/=KeepOffers
      refs=[(txhash i,referenceByteSize mode) | i<-[0..inputRefs-1]]
      baseBody=mkEndorserBlock refs
      variantBody=mkEndorserBlock (refs++[(txhash (inputRefs+2),if any (\(flag,_)->flag `isInfixOf` mode) txSizeTags then 1024 else 0)])
      sizeFor point=encodeEndorserBlockSize (if pointEbHash point==endorserBlockHash baseBody then baseBody else variantBody)
      newHalf point=case policyFor point of
        BodyOnlyOffers->D.OfferedBody (sizeFor point)
        ClosureOffers->D.OfferedClosure
        BothOffers->D.OfferedBodyAndClosure (sizeFor point)
        _->error "newHalf called for unchanged/absent offer"
      shapeOffers offered=M.foldlWithKey' (\acc point _->case policyFor point of
        KeepOffers->acc
        AbsentOffers->M.delete point acc
        _->M.insert point (D.MkPeerOffer (SJust (MkLeiosEbByteSizes 600000 maxBound 12000000)) (newHalf point)) acc)
        offered (D.ebState (current f))
      shapedOffers=onlySources (if changedPolicies then M.map shapeOffers (offers f) else offers f)
      toOld (D.MkPeerOffer bounds halves)=Old.MkPeerOffer bounds $ case halves of
        D.OfferedBody bytes->Old.OfferedBody bytes
        D.OfferedClosure->Old.OfferedClosure
        D.OfferedBodyAndClosure bytes->Old.OfferedBodyAndClosure bytes
      shapedOld=if changedPolicies then M.map (M.map toOld) shapedOffers else onlySources (oldOffers f)
  if maybe False (\n->n<0 || n>elections) wanted then error "unfinished must be in 0..elections" else pure ()
  if sources<0 || sources>peers then error "offering sources must be in 0..registered peers" else pure ()
  if wanted/=Nothing && ("dense" `isInfixOf` mode || takeWhile (/='-') mode=="body") then
    error "mixed completion currently requires distinct election slots and already-acquired bodies" else pure ()
  if maybe False (>0) wanted && takeWhile (/='-') mode=="completed" then
    error "use fresh/saturated/blocked with --unfinished; completed mode starts with no pending jobs" else pure ()
  let updated=f
        { current=(current f){D.ebState=M.mapWithKey maskD (D.ebState (current f))}
        , legacy=(legacy f){Old.ebState=M.mapWithKey maskOld (Old.ebState (legacy f))}
        , legacyNative=(legacyNative f){Old.ebState=M.mapWithKey maskOld (Old.ebState (legacyNative f))}
        , offers=shapedOffers
        , oldOffers=shapedOld
        , offerTimes=M.filterWithKey (\peer _->peer<sources) (offerTimes f)
        , benchmarkHorizon=configuredHorizon spec
        }
  vars <- atomically (readTVar (corePeers f))
  times <- forM (M.toList vars) $ \(peer,v) -> do
    originalTimes <- atomically (readTVar (prTimeVar v))
    let newTimes
          | peer>=sources=M.empty
          | not changedPolicies=originalTimes
          | otherwise=M.mapMaybeWithKey (\point _->case policyFor point of
              KeepOffers->M.lookup point originalTimes
              AbsentOffers->Nothing
              policy->let at=case M.lookup point originalTimes of
                                  Nothing->Time 0
                                  Just saved->fromMaybe (fromMaybe (Time 0) (bodyOfferTime saved)) (closureOfferTime saved)
                       in Just $ case policy of
                            BodyOnlyOffers->OfferTimes (Just at) Nothing
                            ClosureOffers->OfferTimes Nothing (Just at)
                            BothOffers->OfferTimes (Just at) (Just at)
                            _->error "unreachable offer policy") (offers updated M.! peer)
    _ <- evaluate (M.foldl' (\n t->bodyOfferTime t `seq` closureOfferTime t `seq` n+1) (0::Int) newTimes)
    _ <- evaluate (M.foldl' (\n offer->case D.poOffered offer of
      D.OfferedBody bytes->bytes `seq` n+1; D.OfferedBodyAndClosure bytes->bytes `seq` n+1; D.OfferedClosure->n+1) (0::Int) (offers updated M.! peer))
    atomically $ do
      writeTVar (prOfferVar v) (offers updated M.! peer)
      writeTVar (oldOfferVar v) (oldOffers updated M.! peer)
      writeTVar (prTimeVar v) newTimes
    pure (peer,newTimes)
  let finished=updated{offerTimes=if changedPolicies then M.map (M.mapMaybe closureOfferTime) (M.fromList times) else offerTimes updated}
      unfinishedState (D.MkEbState _ state)=case state of D.NoBody->True; D.BodyAcquired pool->not (J.nullJobPool pool); _->False
      noBodyState (D.MkEbState _ state)=case state of D.NoBody->True; _->False
      completedState (D.MkEbState _ state)=case state of D.BodyAcquired pool->J.nullJobPool pool; _->False
      unfinishedPoints=M.size (M.filter unfinishedState (D.ebState (current updated)))
      completedPoints=M.size (M.filter completedState (D.ebState (current updated)))
      focusedUnfinished=M.size (M.filterWithKey (\point state->unfinishedState state && D.isFocusedPoint point (current updated)) (D.ebState (current updated)))
      totalPoints=M.size (D.ebState (current updated))
      noBodyPoints=M.size (M.filter noBodyState (D.ebState (current updated)))
  hPutStrLn stderr ("mixed_snapshot,total_elections="++show elections++",focus_entries="++show (M.size (D.elFocus (current updated)))++",tracked_points="++show totalPoints++",unfinished_points="++show unfinishedPoints++",unfinished_no_body="++show noBodyPoints++",unfinished_pending_txs="++show (unfinishedPoints-noBodyPoints)++",focused_unfinished_points="++show focusedUnfinished++",completed_points="++show completedPoints++",other_points="++show (totalPoints-unfinishedPoints-completedPoints)++",requested_unfinished_elections="++show wanted++",layout="++show (unfinishedLayout spec)++",registered_sources="++show peers++",offering_source_limit="++show sources++",slot_stride="++show (electionStride spec)++",horizon="++show (configuredHorizon spec)++",offer_policy="++show (allOfferPolicy spec)++",unfinished_offer_policy="++show (pendingOfferPolicy spec))
  pure finished

-- Let the original priority walk decide which offers it can naturally prune.
-- Reject histories needing unmodelled queue/network/receipt progress rather
-- than deleting all completed offers or silently discarding admitted requests.
prepareSteadyOld :: Fixture -> IO Fixture
prepareSteadyOld f=do
  let simulate sourceFixture native cap =
        let cfg=(Old.defaultLeiosFetchStaticEnv 60000000){Old.maxRequestedBytesSizePerPeer=cap}
            source=if native then legacyNative sourceFixture else legacy sourceFixture
            initial=if normalizeBaseCredit sourceFixture then source{Old.requestedBytesSizePerPeer=M.map (const cap) (Old.requestedBytesSizePerPeer source)} else source
            (out,requests,drops)=Old.leiosFetchLogicIteration cfg (const (Right maxBound)) (benchmarkHorizon sourceFixture) (oldOffers sourceFixture) M.empty initial
            remaining=M.mapWithKey (\peer offered->maybe offered (\prunes->Old.pruneOffers (NM.toMap prunes) offered) (M.lookup peer drops)) (oldOffers sourceFixture)
         in (out,requests,remaining)
      (matched,matchedRequests,matchedOffers)=simulate f False 262144
      (_,defaultRequests,defaultOffers)=simulate f False 5000000
      (native,nativeRequests,nativeOffers)=simulate f True 5000000
      countRequests=M.foldl' (\n reqs->n+F.length reqs) 0
      offeredCount=M.foldl' (\n offered->n+M.size offered) 0
      admissions=map countRequests [matchedRequests,defaultRequests,nativeRequests]
  if any (>0) admissions then error ("steady-pruned setup admitted requests "++show admissions++"; this needs an explicit dispatch/receipt history, not an offer-only warmup") else pure ()
  if matchedOffers/=defaultOffers || matchedOffers/=nativeOffers then
    error "old configurations leave different offer snapshots; separate baseline histories are required" else pure ()
  let candidate=f{legacy=matched,legacyNative=native,oldOffers=matchedOffers}
      (confirmedMatched,againMatched,confirmedOffers)=simulate candidate False 262144
      (_,againDefault,confirmedDefaultOffers)=simulate candidate False 5000000
      (confirmedNative,againNative,confirmedNativeOffers)=simulate candidate True 5000000
  hPutStrLn stderr ("old_offer_pruning_check,first_admissions="++show admissions++",first_offer_counts="++show (map offeredCount [matchedOffers,defaultOffers,nativeOffers])++",second_admissions="++show (map countRequests [againMatched,againDefault,againNative])++",second_offer_counts="++show (map offeredCount [confirmedOffers,confirmedDefaultOffers,confirmedNativeOffers]))
  if any ((>0) . countRequests) [againMatched,againDefault,againNative]
      || any (/=matchedOffers) [confirmedOffers,confirmedDefaultOffers,confirmedNativeOffers] then
    error "old offer pruning has not reached an unchanged no-admission snapshot; explicit prior history is required" else pure ()
  hPutStrLn stderr ("old_offer_pruning,policy=actual_priority_walk,no_admissions=true,fixed_point_verified=true,before="++show (offeredCount (oldOffers f))++",after="++show (offeredCount matchedOffers)++",completed_offers_behind_barriers_are_retained=true")
  pure candidate{legacy=confirmedMatched,legacyNative=confirmedNative}

-- Explicit chronological history for newly arriving offers: let the original
-- loop clean the completed basis while no unfinished offers are available,
-- verify that no request was admitted, then insert only the arriving offers.
prepareBasisBeforeExtra :: Fixture -> IO Fixture
prepareBasisBeforeExtra f=do
  let complete point=case M.lookup point (D.ebState (current f)) of
        Just (D.MkEbState _ (D.BodyAcquired pool))->J.nullJobPool pool
        _->False
      basis=M.map (M.filterWithKey (\point _->complete point)) (oldOffers f)
      extra=M.map (M.filterWithKey (\point _->not (complete point))) (oldOffers f)
      count=M.foldl' (\n entries->n+M.size entries) 0
  cleaned <- prepareSteadyOld f{oldOffers=basis}
  let restored=M.unionWith M.union (oldOffers cleaned) extra
  hPutStrLn stderr ("old_offer_history,mode=completed_before_extra,completed_basis_before="++show (count basis)++",completed_basis_after="++show (count (oldOffers cleaned))++",new_unfinished_offers="++show (count extra)++",timed_initial_offers="++show (count restored)++",setup_admissions=0")
  pure cleaned{oldOffers=restored}

reset :: Fixture -> IO ()
reset Fixture{runtime,saved,queues,oldOffers,corePeers,coreOutstanding,baseOutstanding,baseReady,current,legacy} = do
  atomically $ do
    writeTVar (R.runtimeFacts runtime) saved
    W.notifyReadiness (R.runtimeReady runtime)
    forM_ queues $ \(q,value) -> writeTVar q value
    peers <- readTVar corePeers
    forM_ (M.toList peers) $ \(peer,vars) -> do
      writeTVar (oldOfferVar vars) (oldOffers M.! peer)
      writeTVar (oldRequestVar vars) S.empty
  modifyMVar_ coreOutstanding (const (pure current))
  modifyMVar_ baseOutstanding (const (pure legacy))
  void (tryTakeMVar baseReady)
  void (tryPutMVar baseReady ())

-- Used only by the supplemental, untimed equivalence fixture.
clearPeerTimes :: Fixture -> Int -> IO ()
clearPeerTimes f peer = atomically $ do
  peers <- readTVar (corePeers f)
  writeTVar (prTimeVar (peers M.! peer)) M.empty

-- Generate owner/multiplicity/request-index state through real PR admission,
-- then put those attempts on an unexpired physical FIFO. This distinguishes
-- healthy-owner refusals from the previous unrelated sentinel debt fixtures.
primeOwned :: Fixture -> IO Fixture
primeOwned f@Fixture{runtime,current,legacy,legacyNative,offers,offerTimes,benchmarkHorizon} = do
  (out,_) <- D.assignRequestsObserved runtime (Time 100) (const (Right maxBound)) benchmarkHorizon offerTimes offers current
  first <- atomically (readTVar (R.runtimeFacts runtime))
  forM_ (M.toList (R.sessions first)) $ \(peer,session) -> do
    let client=R.Client runtime peer (R.invocation session)
        sendAll = do
          next <- atomically (R.takeRequest client)
          case next of
            Nothing -> pure ()
            Just (key,_) -> do
              sent <- atomically (R.commitRequest client key)
              if sent then atomically (R.observeSend client (Time 100)) else error "owned fixture commitment refused"
              sendAll
    sendAll
  facts <- atomically (readTVar (R.runtimeFacts runtime))
  qs <- forM (M.elems (R.sessions facts)) $ \session -> do
    value <- atomically (readTVar (R.queued session))
    pure (R.queued session,value)
  let oldState (D.MkEbState onset (D.BodyAcquired pool)) = Old.MkEbState onset (Old.BodyAcquired pool)
      oldState _ = error "owned fixture only supports acquired bodies"
      adapt old = old
        { Old.ebState=M.map oldState (D.ebState out)
        , Old.requestedJobsPerPeer=D.requestedJobsPerPeer out
        , Old.requestedBytesSizePerPeer=M.fromList [(peer,fromIntegral bytes) | peer<-M.keys (R.sessions facts), let bytes=L.transactionBytes (L.usage peer (R.ledger facts)), bytes>0]
        , Old.leiosFetchPrng=D.leiosFetchPrng out
        }
  hPutStrLn stderr ("primed_owners,leases="++show (M.size (L.leases (R.ledger facts)))++",per_peer_usage="++show (map (\p->L.usage p (R.ledger facts)) (M.keys (R.sessions facts)))++",blocked="++show (filter (\p->R.blocked p facts) (M.keys (R.sessions facts)))++",deadline="++show (R.nextDeadline facts)++",base_counter_policy=actual_queued_bytes")
  pure f{current=out,saved=facts,queues=qs,legacy=adapt legacy,legacyNative=adapt legacyNative,normalizeBaseCredit=False}

{-# NOINLINE runCurrent #-}
runCurrent :: Fixture -> Int -> IO Int
runCurrent Fixture{runtime,current,offers,offerTimes,benchmarkHorizon} n = do
  (out,reports) <- D.assignRequestsObserved runtime (Time (100+fromIntegral n / 1000000)) (const (Right maxBound)) benchmarkHorizon offerTimes offers current
  facts <- atomically (readTVar (R.runtimeFacts runtime))
  evaluate (M.size (D.ebState out) + length reports + M.size (L.leases (R.ledger facts)))

-- One non-waiting leiosFetchDecisionLoop iteration with fixed ledger inputs.
-- Keep the production snapshot's laziness: unused inner timestamp projections
-- are not forced just to make an isolated component look expensive.
{-# NOINLINE runCurrentCore #-}
runCurrentCore :: Fixture -> Int -> IO Int
runCurrentCore Fixture{runtime,corePeers,coreOutstanding,benchmarkHorizon} n = do
  due <- atomically (R.nextDeadline <$> readTVar (R.runtimeFacts runtime))
  !_ <- evaluate (maybe (0::Int) (\at->at `seq` 1) due)
  _ <- W.waitForWakeup (R.runtimeReady runtime) due
  _ <- getMonotonicTime
  let now=Time (100+fromIntegral n / 1000000)
  reports <- modifyMVar coreOutstanding $ \outstanding -> do
    (capturedOffers,capturedTimes) <- atomically $ do
      peers <- readTVar corePeers
      capturedOffers <- traverse (readTVar . prOfferVar) peers
      capturedTimes <- traverse (fmap (M.mapMaybe closureOfferTime) . readTVar . prTimeVar) peers
      pure (capturedOffers,capturedTimes)
    (before,expired,charges,blocked) <- atomically $ do
      before <- readTVar (R.runtimeFacts runtime)
      let (expired,charges)=R.expireHeadsObserved now (`D.workStillNeeded` outstanding) before
      writeTVar (R.runtimeFacts runtime) expired
      blocked <- A.blockedChanges runtime
      pure (before,expired,charges,blocked)
    let !penalties=A.penaltyChanges charges
        !expiries=A.expiryChanges runtime now before expired
        transitions=penalties++expiries++blocked
    (updated,admitted) <- D.assignRequestsObserved runtime now (const (Right maxBound)) benchmarkHorizon capturedTimes capturedOffers outstanding
    pure (updated,transitions++admitted)
  A.emitObservations nullTracer nullTracer reports
  evaluate (length reports)

{-# NOINLINE runOldCoreWithCredit #-}
runOldCoreWithCredit :: Bool -> Word32 -> Fixture -> Int -> IO Int
runOldCoreWithCredit native cap Fixture{legacy,legacyNative,normalizeBaseCredit,corePeers,baseOutstanding,baseReady,benchmarkHorizon} n = do
  () <- takeMVar baseReady
  _ <- getMonotonicTime
  (requests,offerDrops,peers) <- modifyMVar baseOutstanding $ \_ -> do
    (peers,capturedOffers) <- atomically $ do
      peers <- readTVar corePeers
      captured <- traverse (readTVar . oldOfferVar) peers
      pure (peers,captured)
    let cfg=(Old.defaultLeiosFetchStaticEnv 60000000){Old.maxRequestedBytesSizePerPeer=cap}
        source=if native then legacyNative else legacy
        initial=if normalizeBaseCredit then source{Old.requestedBytesSizePerPeer=M.map (const cap) (Old.requestedBytesSizePerPeer source)} else source
        (!out,requests,offerDrops)=Old.leiosFetchLogicIteration cfg (const (Right maxBound)) benchmarkHorizon capturedOffers (M.map (const IsNotBigLedgerPeer) peers) initial
    pure (out,(requests,offerDrops,peers))
  atomically $ do
    forM_ (M.toList offerDrops) $ \(peer,drops) -> forM_ (M.lookup peer peers) $ \vars ->
      modifyTVar (oldOfferVar vars) (Old.pruneOffers (NM.toMap drops))
    forM_ (M.toList requests) $ \(peer,reqs) -> forM_ (M.lookup peer peers) $ \vars ->
      modifyTVar (oldRequestVar vars) (<> NS.toSeq reqs)
  let !count=M.foldl' (\total reqs->total+F.length reqs) 0 requests
  _ <- getMonotonicTime
  n `seq` evaluate count

{-# NOINLINE runOld #-}
runOld :: Fixture -> Int -> IO Int
runOld = runOldWithCredit False 262144

{-# NOINLINE runOldDefault #-}
runOldDefault :: Fixture -> Int -> IO Int
runOldDefault = runOldWithCredit False 5000000

{-# NOINLINE runOldNative #-}
runOldNative :: Fixture -> Int -> IO Int
runOldNative = runOldWithCredit True 5000000

{-# NOINLINE runOldWithCredit #-}
runOldWithCredit :: Bool -> Word32 -> Fixture -> Int -> IO Int
runOldWithCredit native cap Fixture{legacy,legacyNative,oldOffers,normalizeBaseCredit,benchmarkHorizon} n = do
  let cfg=(Old.defaultLeiosFetchStaticEnv 60000000){Old.maxRequestedBytesSizePerPeer=cap}
      source=if native then legacyNative else legacy
      initial=if normalizeBaseCredit then source{Old.requestedBytesSizePerPeer=M.map (const cap) (Old.requestedBytesSizePerPeer source)} else source
      (out,reqs,drops)=Old.leiosFetchLogicIteration cfg (const (Right maxBound)) benchmarkHorizon oldOffers M.empty initial
      -- Traverse results without serializing payload/context, and force the
      -- output maps as the former kernel's publication would.
      !size=M.size (Old.ebState out)+M.foldl' (\a req -> F.foldl' (\b r -> r `seq` b+1) a req) 0 reqs+M.foldl' (\a drop -> drop `seq` a+1) 0 drops
  n `seq` evaluate size

measure :: Fixture -> (Fixture -> Int -> IO Int) -> Int -> IO (Double,Double,Double,Int,Int)
measure f action n = do
  reset f
  performMajorGC
  before <- getRTSStats
  w0 <- getMonotonicTimeNSec
  c0 <- getCPUTime
  !workResult <- action f n
  c1 <- getCPUTime
  w1 <- getMonotonicTimeNSec
  performMajorGC
  after <- getRTSStats
  facts <- atomically (readTVar (R.runtimeFacts (runtime f)))
  let newLeases=M.size (L.leases (R.ledger facts))-M.size (L.leases (R.ledger (saved f)))
  pure (fromIntegral (w1-w0)/1000000, fromIntegral (c1-c0)/1000000000,
        fromIntegral (allocated_bytes after-allocated_bytes before)/1048576,workResult,newLeases)

median :: [Double] -> Double
median xs = sort xs !! (length xs `div` 2)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    es:vs:ps:js:mode:rs:extra -> do
      let [e,v,p,j,r]=map read [es,vs,ps,js,rs]
          mixed=parseMixedOptions extra
      initial <- makeFixture e v p j mode (electionStride mixed)
      shaped <- prepareMixed e p j mode mixed initial
      primed <- if "owned" `isInfixOf` mode then primeOwned shaped else pure shaped
      prepared <- if basisBeforeExtra mixed then prepareBasisBeforeExtra primed
        else if steadyOldOffers mixed then prepareSteadyOld primed else pure primed
      if checkOnly mixed then exitSuccess else pure ()
      let core="core" `isInfixOf` mode
          -- Production owns OfferTimes; only the planner-only harness needs
          -- this separate preprojected input after fixture construction.
          f=if core then prepared{offerTimes=M.empty} else prepared
      reset f
      let newAction fixture sample=if core then runCurrentCore fixture (sample+if "expire" `isInfixOf` mode then 2000000 else 0) else runCurrent fixture sample
          oldAction native cap=if core then runOldCoreWithCredit native cap else runOldWithCredit native cap
          actions=[("current",newAction),("base-matched-credit",oldAction False 262144),("base-default-credit",oldAction False 5000000),("base-native-defaults",oldAction True 5000000)]
      warmResult <- newAction f 0
      if core then hPutStrLn stderr ("warmup_core_observations,"++show warmResult) else pure ()
      warmFacts <- atomically (readTVar (R.runtimeFacts (runtime f)))
      hPutStrLn stderr ("warmup_leases,"++mode++",before="++show (M.size (L.leases (R.ledger (saved f))))++",after="++show (M.size (L.leases (R.ledger warmFacts))))
      reset f
      baseWarm <- oldAction False 262144 f 0
      if core then hPutStrLn stderr ("warmup_base_matched_requests,"++show baseWarm) else pure ()
      forM_ actions $ \(label,action) -> do
        samples <- mapM (measure f action) [1..r]
        forM_ (zip [1::Int ..] samples) $ \(i,(wall,cpu,alloc,workResult,newLeases)) ->
          hPrintf stderr "sample,%s,%d,%d,%d,%d,%s,%d,%.6f,%.6f,%.6f,%d,%d\n" label e (e*v) p j mode i wall cpu alloc workResult newLeases
        let ws=[w | (w,_,_,_,_)<-samples]; cs=[c | (_,c,_,_,_)<-samples]; as=[a | (_,_,a,_,_)<-samples]
        printf "%s,%d,%d,%d,%d,%s,%d,%.3f,%.3f,%.3f,%.3f\n" label e (e*v) p j mode r (median ws) (median cs) (median as) (maximum ws)
    _ -> error "usage: bench ELECTIONS POINTS_PER_ELECTION PEERS JOBS_PER_POOL MODE RUNS +RTS -T -N1"
