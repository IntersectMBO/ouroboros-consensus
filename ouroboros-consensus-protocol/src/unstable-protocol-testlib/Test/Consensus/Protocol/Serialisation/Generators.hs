{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Generators suitable for serialisation. Note that these are not guaranteed
-- to be semantically correct at all, only structurally correct.
module Test.Consensus.Protocol.Serialisation.Generators () where

import Cardano.Crypto.Hash (Hash (UnsafeHash))
import Cardano.Slotting.Slot
  ( SlotNo (SlotNo)
  , WithOrigin (At, Origin)
  )
import qualified Data.ByteString.Short as SBS
import qualified Data.Strict.Either as Strict
import Ouroboros.Consensus.Leios.Protocol (LeiosAnnouncement (..))
import Ouroboros.Consensus.Protocol.PolyPraos (WhyNotCertifiable (..))
import Ouroboros.Consensus.Protocol.Praos
  ( PolyPraosState (PraosState)
  )
import qualified Ouroboros.Consensus.Protocol.Praos as Praos
import Ouroboros.Consensus.Protocol.Praos.Common (pureLeiosOnly)
import Test.Cardano.Ledger.Shelley.Serialisation.EraIndepGenerators ()
import Test.Cardano.Protocol.Leios.BlockHeader.Arbitrary ()
import Test.Cardano.Protocol.Praos.BlockHeader.Arbitrary ()
import Test.QuickCheck (Arbitrary (..), Gen, choose, elements, oneof, vectorOf)

instance Arbitrary LeiosAnnouncement where
  arbitrary =
    MkLeiosAnnouncement
      <$> arbitrary
      <*> (UnsafeHash . SBS.pack <$> vectorOf 32 arbitrary)
      <*> arbitrary

instance
  ( Applicative (Praos.WhenLeios proto)
  , Traversable (Praos.WhenLeios proto)
  ) =>
  Arbitrary (PolyPraosState proto)
  where
  arbitrary =
    PraosState
      <$> oneof
        [ pure Origin
        , At <$> (SlotNo <$> choose (1, 10))
        ]
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> traverse (\() -> genCertifiable) (pureLeiosOnly ())

genCertifiable :: Gen (Strict.Either WhyNotCertifiable LeiosAnnouncement)
genCertifiable =
  oneof
    [ Strict.Left <$> arbitrary
    , Strict.Right <$> arbitrary
    ]

instance Arbitrary WhyNotCertifiable where
  arbitrary = elements [NothingAnnounced, AnnouncedInPreviousEra, AnnouncedInPreviousEpoch]
