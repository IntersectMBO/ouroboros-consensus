{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | This module is a derivative of "Data.MemPack" but we provide something that
-- will be used to " index " the serialization.
--
-- The idea is that we can use this in the Cardano block to avoid serializing a
-- tag next to the TxOut, as the Ledger layer establishes the property that
-- TxOuts are forwards deserializable, meaning we can read them in any later
-- era.
module Ouroboros.Consensus.Util.IndexedMemPack
  ( IndexedMemPack (..)
  , MemPack (..)
  , indexedPackByteString
  , indexedPackByteArray
  , indexedUnpackError
  , indexedUnpack
  ) where

import Data.Array.Byte (ByteArray (..))
import Data.ByteString (ByteString)
import Data.MemPack
import Data.MemPack.Buffer
import Data.MemPack.Error
import Data.Proxy
import GHC.Stack
import Ouroboros.Consensus.Ledger.Tables.MapKind

-- | See 'MemPack'.
class IndexedMemPack l blk a where
  indexedPackedByteCount :: l blk EmptyMK -> a -> Int
  indexedPackM :: l blk EmptyMK -> a -> Pack s ()
  indexedUnpackM :: Buffer b => forall s. l blk EmptyMK -> Unpack s b a
  indexedTypeName :: Proxy a -> l blk EmptyMK -> String

indexedPackByteString ::
  forall a l blk. (IndexedMemPack l blk a, HasCallStack) => l blk EmptyMK -> a -> ByteString
indexedPackByteString idx = pinnedByteArrayToByteString . indexedPackByteArray True idx
{-# INLINE indexedPackByteString #-}

indexedPackByteArray ::
  forall a l blk.
  (IndexedMemPack l blk a, HasCallStack) =>
  Bool ->
  l blk EmptyMK ->
  a ->
  ByteArray
indexedPackByteArray isPinned idx a =
  packWithByteArray
    isPinned
    (indexedTypeName (Proxy @a) idx)
    (indexedPackedByteCount idx a)
    (indexedPackM idx a)
{-# INLINE indexedPackByteArray #-}

indexedUnpackError ::
  forall l blk a b. (Buffer b, IndexedMemPack l blk a, HasCallStack) => l blk EmptyMK -> b -> a
indexedUnpackError idx = unpackWithError (indexedTypeName (Proxy @a) idx) (indexedUnpackM idx)
{-# INLINE indexedUnpackError #-}

indexedUnpack ::
  forall l blk a b.
  (IndexedMemPack l blk a, Buffer b, HasCallStack) => l blk EmptyMK -> b -> Either SomeError a
indexedUnpack idx = unpackWith (indexedTypeName (Proxy @a) idx) (indexedUnpackM idx)
{-# INLINE indexedUnpack #-}
