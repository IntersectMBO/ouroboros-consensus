{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeApplications #-}

-- | Checks 'inlineEndorserBlockTxs', which node-to-client ChainSync uses to
-- send a CertRB with the transactions of the EB it certifies, and
-- 'applyInlinedEndorserBlockTxs', which clients use to apply that CertRB.
module Test.Consensus.Cardano.SupportsLeios
  ( tests

    -- * Generators, also used by the ChainSync server tests
  , genCertRb
  , genLeiosRb
  , genEbTxs
  , serialisedEb
  , firstExample

    -- * Checks, also used by the ChainSync server tests
  , txIdsOf
  , bodyHashMatches
  ) where

import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Block (EbReferencesAnnouncement)
import qualified Cardano.Ledger.Block as SL
import Cardano.Ledger.Core (Tx, TxLevel (TopTx))
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Hashes (originalBytes)
import qualified Cardano.Ledger.TxIn as SL (TxId)
import Cardano.Protocol.Leios.BlockHeader
  ( Header (..)
  , HeaderBody (..)
  , HeaderBodyRaw (..)
  , headerBody
  , headerSig
  , mkHeaderBody
  )
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.SOP.BasicFunctors (I (..), unI)
import Data.SOP.Functors (Flip (..))
import Data.SOP.Strict (NP (..), NS (..), unZ)
import Lens.Micro ((^.))
import Ouroboros.Consensus.Block
import Ouroboros.Consensus.Cardano.Block
import Ouroboros.Consensus.Cardano.Node ()
import Ouroboros.Consensus.HardFork.Combinator
  ( HardForkBlock (..)
  , HardForkLedgerConfig (..)
  , LedgerState (..)
  , OneEraBlock (..)
  , PerEraLedgerConfig (..)
  , WrapPartialLedgerConfig (..)
  , initHardForkState
  )
import qualified Ouroboros.Consensus.HardFork.Combinator.State as State
import qualified Ouroboros.Consensus.HardFork.History as History
import Ouroboros.Consensus.HardFork.Simple (TriggerHardFork (..))
import Ouroboros.Consensus.Ledger.Basics
  ( ComputeLedgerEvents (..)
  , LedgerConfig
  , LedgerResult (..)
  )
import Ouroboros.Consensus.Ledger.Tables
  ( HasLedgerTables (..)
  , ReadLedgerTables
  )
import qualified Ouroboros.Consensus.Ledger.Tables.Diff as Diff
import Ouroboros.Consensus.Ledger.Tables.MapKind (DiffMK (..), EmptyMK)
import Ouroboros.Consensus.Ledger.Tables.Utils (emptyLedgerTables, forgetLedgerTables)
import Ouroboros.Consensus.Leios.Types (LeiosTx (..), SerialisedEndorserBlock (..))
import Ouroboros.Consensus.Shelley.HFEras (StandardDijkstraBlock)
import Ouroboros.Consensus.Shelley.Ledger
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import Ouroboros.Network.Block (Serialised (..))
import Test.Cardano.Ledger.Dijkstra.Arbitrary
  ( genSmallDijkstraCertBlockBody
  , genSmallDijkstraTxsBlockBody
  )
import qualified Test.Consensus.Byron.Examples as Byron
import qualified Test.Consensus.Cardano.Examples as Cardano
import qualified Test.Consensus.Shelley.Examples as Shelley
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Test.Tasty.QuickCheck (testProperty)
import Test.Util.Serialisation.Examples (Examples (..))

tests :: TestTree
tests =
  testGroup
    "SupportsLeios"
    [ testGroup
        "inlineEndorserBlockTxs"
        [ testProperty
            "a Dijkstra CertRB gets the EB's transactions, under the same hash"
            prop_dijkstraCertRb
        , testCase
            "a block in an era without Leios is refused"
            test_eraWithoutLeios
        ]
    , testGroup
        "applyInlinedEndorserBlockTxs"
        [ testProperty
            "a CertRB gives what the Dijkstra era gives on its own"
            prop_certRbAsInEra
        , testProperty
            "a block that certifies nothing comes back as it is, also as the first block of an era"
            prop_noCertificate
        , testCase
            "a Byron block comes back as it is"
            test_byronBlock
        , testProperty
            "a CertRB on a state from another era is refused"
            prop_certRbFromOtherEra
        ]
    ]

-- | The result keeps the CertRB's hash and certificate, and has the EB's
-- transactions in order. Its header's body hash no longer matches the body:
-- deliberately, as that is what node-to-client ChainSync sends.
--
-- 20 cases: the transactions don't change what the function does, and Dijkstra
-- transactions are slow to generate.
prop_dijkstraCertRb :: Property
prop_dijkstraCertRb =
  withNumTests 20 . forAllShow genCertRb (show . blockPoint) $ \certRb ->
    forAllShow genEbTxs (show . map Core.txIdTx) $ \ebTxs ->
      case inlineEndorserBlockTxs (serialisedEb ebTxs) certRb of
        Left err -> counterexample (show err) False
        Right got ->
          conjoin
            [ counterexample "hash" $ blockHash got === blockHash certRb
            , counterexample "certificate" $ blockLeiosCert got === blockLeiosCert certRb
            , counterexample "transactions" $ txIdsOf got === map Core.txIdTx ebTxs
            , counterexample "body hash of the stored CertRB" $ bodyHashMatches certRb
            , counterexample "body hash of the result" $ not (bodyHashMatches got)
            ]

test_eraWithoutLeios :: IO ()
test_eraWithoutLeios =
  assertBool "expected Left" . isLeft $
    inlineEndorserBlockTxs (serialisedEb []) (BlockConway (firstExample Shelley.examplesConway))

-- | Going through the hard fork combinator gives the same state, UTxO changes,
-- events and block as calling the Dijkstra era directly.
--
-- It uses a chain with only the Dijkstra era, as the Cardano example state
-- for Dijkstra has a slot from before Dijkstra starts.
prop_certRbAsInEra :: Property
prop_certRbAsInEra =
  withNumTests 20 . forAllShow genCertRb (show . blockPoint) $ \certRb ->
    forAllShow genEbTxs (show . map Core.txIdTx) $ \ebTxs -> ioProperty $ do
      Right (BlockDijkstra sent) <-
        pure $ inlineEndorserBlockTxs (serialisedEb ebTxs) certRb
      Right (hardFork, hardForkBlk) <-
        applyInlinedEndorserBlockTxs
          ComputeLedgerEvents
          dijkstraOnlyConfig
          noTables
          (HardForkBlock (OneEraBlock (Z (I sent))))
          (HardForkLedgerState (initHardForkState (Flip dijkstraState)))
      Right (dijkstra, dijkstraBlk) <-
        applyInlinedEndorserBlockTxs ComputeLedgerEvents dijkstraConfig noTables sent dijkstraState
      let inEra = unFlip . unZ . State.tip . hardForkLedgerStatePerEra $ lrResult hardFork
          blkInEra = unI . unZ . getOneEraBlock $ getHardForkBlock hardForkBlk
      pure $
        conjoin
          [ counterexample "state" $
              forgetLedgerTables inEra === forgetLedgerTables (lrResult dijkstra)
          , counterexample "UTxO changes" $
              diffSize (lrResult hardFork) === diffSize (lrResult dijkstra)
          , counterexample "events" $
              length (lrEvents hardFork) === length (lrEvents dijkstra)
          , counterexample "block" $ blockHash blkInEra === blockHash dijkstraBlk
          , counterexample "block back to how the node stores it" $
              bodyHashMatches (BlockDijkstra blkInEra)
          ]
 where
  dijkstraConfig = firstExample' (exampleLedgerConfig Shelley.examplesDijkstra)
  dijkstraState = firstExample' (exampleLedgerState Shelley.examplesDijkstra)

  dijkstraOnlyConfig :: LedgerConfig (HardForkBlock '[StandardDijkstraBlock])
  dijkstraOnlyConfig =
    HardForkLedgerConfig
      (History.singletonShape (shelleyEraParams Shelley.testShelleyGenesis (Proxy @DijkstraEra)))
      ( PerEraLedgerConfig $
          WrapPartialLedgerConfig
            (ShelleyPartialLedgerConfig dijkstraConfig TriggerHardForkNotDuringThisExecution)
            :* Nil
      )

  diffSize :: HasLedgerTables LedgerState blk => LedgerState blk DiffMK -> Int
  diffSize = Diff.size . getDiffMK . getLedgerTables . projectLedgerTables

-- | A block that certifies nothing comes back unchanged. This includes the
-- first block of a new era, whose state is still from the old era.
prop_noCertificate :: Property
prop_noCertificate =
  withNumTests 20 . forAllShow (genLeiosRb False SNothing) (show . blockPoint) $ \blk ->
    conjoin
      [ counterexample era $ ioProperty $ comesBackAsItIs blk (cardanoState era)
      | era <- ["Conway", "Dijkstra"]
      ]

test_byronBlock :: IO ()
test_byronBlock =
  comesBackAsItIs (BlockByron (firstExample Byron.examples)) (cardanoState "Byron")
    >>= assertBool "expected the block and state back"

prop_certRbFromOtherEra :: Property
prop_certRbFromOtherEra =
  withNumTests 5 . forAllShow genCertRb (show . blockPoint) $ \certRb -> ioProperty $ do
    result <-
      applyInlinedEndorserBlockTxs OmitLedgerEvents cardanoConfig noTables certRb (cardanoState "Conway")
    pure $ case result of
      Left err -> err === BlockFromOtherEraApplyEndorserBlock
      Right _ -> counterexample "expected Left" False

-- | Call 'applyInlinedEndorserBlockTxs' and check that it changed nothing
comesBackAsItIs ::
  CardanoBlock StandardCrypto -> LedgerState (CardanoBlock StandardCrypto) EmptyMK -> IO Bool
comesBackAsItIs blk st = do
  result <- applyInlinedEndorserBlockTxs ComputeLedgerEvents cardanoConfig noTables blk st
  pure $ case result of
    Right (LedgerResult{lrEvents, lrResult}, blk') ->
      null lrEvents
        && forgetLedgerTables lrResult == st
        && blockHash blk' == blockHash blk
    Left _ -> False

{-------------------------------------------------------------------------------
  Generators
-------------------------------------------------------------------------------}

-- | A CertRB in the form the node stores it: a certificate in its body and no
-- transactions.
genCertRb :: Gen (CardanoBlock StandardCrypto)
genCertRb = genLeiosRb True SNothing

-- | A Dijkstra block built on the example block's header, with the given
-- certificate flag and announcement. Its body holds a certificate if the flag
-- is set, and transactions otherwise.
genLeiosRb ::
  Bool ->
  StrictMaybe EbReferencesAnnouncement ->
  Gen (CardanoBlock StandardCrypto)
genLeiosRb containsCert announcement = do
  body <-
    if containsCert
      then genSmallDijkstraCertBlockBody @DijkstraEra
      else genSmallDijkstraTxsBlockBody @DijkstraEra
  pure . BlockDijkstra . mkShelleyBlock $
    SL.Block (Header (hb' body) (headerSig hdr)) body
 where
  SL.Block hdr _ = shelleyBlockRaw (firstExample Shelley.examplesDijkstra)
  hb = headerBody hdr
  hb' body =
    mkHeaderBody (Proxy @DijkstraEra) $
      HeaderBodyRaw
        { hbrBlockNo = hbBlockNo hb
        , hbrSlotNo = hbSlotNo hb
        , hbrPrev = hbPrev hb
        , hbrVk = hbVk hb
        , hbrVrfVk = hbVrfVk hb
        , hbrVrfRes = hbVrfRes hb
        , hbrBodySize = hbBodySize hb
        , hbrBodyHash = Core.hashBlockBody body
        , hbrOCert = hbOCert hb
        , hbrVersionInfo = hbVersionInfo hb
        , hbrBlockBodyContainsLeiosCert = containsCert
        , hbrEbReferencesAnnouncement = announcement
        }

-- | 1 to 5 small transactions, in order.
genEbTxs :: Gen [Tx TopTx DijkstraEra]
genEbTxs = do
  n <- choose (1, 5)
  (concat <$> vectorOf n (resize 5 genTxs)) `suchThat` (not . null)
 where
  genTxs = toList . (^. Core.txSeqBlockBodyL) <$> genSmallDijkstraTxsBlockBody @DijkstraEra

{-------------------------------------------------------------------------------
  Helpers
-------------------------------------------------------------------------------}

-- | An EB with these transactions, as the LeiosDB stores it.
-- 'inlineEndorserBlockTxs' reads only the transactions, so the endorsement is
-- left empty.
serialisedEb :: [Tx TopTx DijkstraEra] -> SerialisedEndorserBlock
serialisedEb txs =
  MkSerialisedEndorserBlock
    { serialisedEndorsement = Serialised mempty
    , serialisedTransactions = map (MkLeiosTx . originalBytes) txs
    }

-- | The transaction IDs in a Dijkstra block's body, in order.
txIdsOf :: CardanoBlock StandardCrypto -> [SL.TxId]
txIdsOf = \case
  BlockDijkstra blk ->
    let SL.Block _ body = shelleyBlockRaw blk
     in map Core.txIdTx (toList (body ^. Core.txSeqBlockBodyL))
  _ -> []

-- | Whether the body hash in the header matches the body.
bodyHashMatches :: CardanoBlock StandardCrypto -> Bool
bodyHashMatches = \case
  BlockDijkstra blk ->
    let SL.Block hdr body = shelleyBlockRaw blk
     in Core.hashBlockBody body == hbBodyHash (headerBody hdr)
  _ -> True

-- | The tables of an empty UTxO.
noTables :: (Monad m, HasLedgerTables LedgerState blk) => ReadLedgerTables m blk
noTables _keys = pure emptyLedgerTables

cardanoConfig :: LedgerConfig (CardanoBlock StandardCrypto)
cardanoConfig = firstExample' (exampleLedgerConfig Cardano.examples)

-- | The example ledger state of an era.
cardanoState :: String -> LedgerState (CardanoBlock StandardCrypto) EmptyMK
cardanoState era =
  case lookup (Just era) (exampleLedgerState Cardano.examples) of
    Just st -> st
    Nothing -> error $ "cardanoState: no example ledger state for " <> era

firstExample' :: [(a, b)] -> b
firstExample' = \case
  (_, x) : _ -> x
  [] -> error "firstExample': no example"

firstExample :: Examples blk -> blk
firstExample examples = case exampleBlock examples of
  (_, blk) : _ -> blk
  [] -> error "firstExample: no example block"
