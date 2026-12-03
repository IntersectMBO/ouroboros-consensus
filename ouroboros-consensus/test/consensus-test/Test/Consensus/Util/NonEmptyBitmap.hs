{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Property-based tests for 'Ouroboros.Consensus.Util.NonEmptyBitmap'.
--
-- Vendored from @Test.Data.Bitmap.Strict.NonEmpty@ in the
-- @gdeest\/cardano-base@ branch of the unmerged cardano-base PR #700
-- (commit @3c6dce6c35e3fec18bf4deff4c445b6dcf8a7cf0@), ported from
-- @hspec@\/@hspec-quickcheck@ to this project's @tasty@\/@tasty-quickcheck@.
-- Drop this copy once #700 lands and depend on the real module's own tests
-- instead.
module Test.Consensus.Util.NonEmptyBitmap (tests) where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Bits (setBit)
import qualified Data.IntSet as IntSet
import qualified Data.IntSet.NonEmpty as NEIntSet
import Data.List.NonEmpty (NonEmpty (..), (<|))
import Data.Primitive.ByteArray (byteArrayFromList, foldrByteArray)
import Data.Word (Word16, Word8)
import Ouroboros.Consensus.Util.NonEmptyBitmap (NonEmptyBitmap)
import qualified Ouroboros.Consensus.Util.NonEmptyBitmap as NEBitmap
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, Property, choose, forAll, testProperty, vectorOf, (===), (==>))

tests :: TestTree
tests =
  testGroup
    "NonEmptyBitmap"
    [ testProperty "prop_roundtrip_toIndices" prop_roundtrip_toIndices
    , testProperty "prop_mkNonEmptyBitmapAcceptsRawByteArray" prop_mkNonEmptyBitmapAcceptsRawByteArray
    , testProperty "prop_numSetBitsAgreesWithToIndices" prop_numSetBitsAgreesWithToIndices
    , testProperty "prop_toIndicesPrefixIsPrefix" prop_toIndicesPrefixIsPrefix
    , testProperty "prop_fromIndicesRejectsOutOfRange" prop_fromIndicesRejectsOutOfRange
    , testProperty "prop_mkNonEmptyBitmapRejectsPaddingBit" prop_mkNonEmptyBitmapRejectsPaddingBit
    , testProperty "prop_mkNonEmptyBitmapRejectsWrongLength" prop_mkNonEmptyBitmapRejectsWrongLength
    , testProperty "prop_mkNonEmptyBitmapRejectsNoBitSet" prop_mkNonEmptyBitmapRejectsNoBitSet
    , testCase "mkNonEmptyBitmap rejects a non-positive number of bits" $ do
        fmap NEBitmap.bitmapNumBits (mkBitmapMaybe 0 []) @?= Nothing
        fmap NEBitmap.bitmapNumBits (mkBitmapMaybe (-3) []) @?= Nothing
    , testCase "toIndicesPrefix rejects a negative or too large number of bits" $ do
        let bm = fromIndicesOrFail 10 (0 :| [2, 9])
        assertErrorCall (evaluate (IntSet.size (NEBitmap.toIndicesPrefix (-1) bm)))
        assertErrorCall (evaluate (IntSet.size (NEBitmap.toIndicesPrefix 11 bm)))
    , testCase "serialises MSB-first: index i is bit 7 - (i mod 8) of byte (i div 8)" $ do
        toBytes (fromIndicesOrFail 10 (0 :| [2, 9])) @?= [0xA0, 0x40]
        toBytes (fromIndicesOrFail 1 (0 :| [])) @?= [0x80]
        fmap (NEIntSet.toList . NEBitmap.toIndices) (mkBitmapMaybe 10 [0xA0, 0x40])
          @?= Just (0 :| [2, 9])
    ]

-- * Properties

-- | Converting from indices to bitmap and back preserves the indices.
prop_roundtrip_toIndices :: Property
prop_roundtrip_toIndices =
  forAll genNumBits $ \n ->
    forAll (genIndices n) $ \indices ->
      NEIntSet.fromList (fromIntegral @Word16 @Int <$> indices)
        === NEBitmap.toIndices (fromIndicesOrFail n indices)

-- | 'NEBitmap.mkNonEmptyBitmap' accepts the bytes of any bitmap built by
-- 'NEBitmap.fromIndices', and gives back the same bitmap.
prop_mkNonEmptyBitmapAcceptsRawByteArray :: Property
prop_mkNonEmptyBitmapAcceptsRawByteArray =
  forAll genNumBits $ \n ->
    forAll (genIndices n) $ \indices ->
      let bm = fromIndicesOrFail n indices
       in NEBitmap.mkNonEmptyBitmap n (NEBitmap.bitmapRawByteArray bm) === Just bm

-- | 'NEBitmap.numSetBits' agrees with the size of 'NEBitmap.toIndices'.
prop_numSetBitsAgreesWithToIndices :: Property
prop_numSetBitsAgreesWithToIndices =
  forAll genNumBits $ \n ->
    forAll (genIndices n) $ \indices ->
      let bm = fromIndicesOrFail n indices
       in NEBitmap.numSetBits bm === NEIntSet.size (NEBitmap.toIndices bm)

-- | 'NEBitmap.toIndicesPrefix' gives the indices of 'NEBitmap.toIndices' below
-- the requested number of bits.
prop_toIndicesPrefixIsPrefix :: Property
prop_toIndicesPrefixIsPrefix =
  forAll genNumBits $ \n ->
    forAll (genIndices n) $ \indices ->
      forAll (choose (0, n)) $ \k ->
        let bm = fromIndicesOrFail n indices
         in NEBitmap.toIndicesPrefix k bm
              === IntSet.filter (< k) (NEIntSet.toSet (NEBitmap.toIndices bm))

-- | 'NEBitmap.fromIndices' rejects an index that is not below the number of
-- bits.
prop_fromIndicesRejectsOutOfRange :: Property
prop_fromIndicesRejectsOutOfRange =
  forAll genNumBits $ \n ->
    forAll (genIndices n) $ \indices ->
      forAll (choose (n, fromIntegral (maxBound :: Word16))) $ \bad ->
        fmap NEBitmap.bitmapNumBits (NEBitmap.fromIndices @_ @Maybe n (fromIntegral bad <| indices))
          === Nothing

-- | 'NEBitmap.mkNonEmptyBitmap' rejects a bit set beyond the last index.
prop_mkNonEmptyBitmapRejectsPaddingBit :: Property
prop_mkNonEmptyBitmapRejectsPaddingBit =
  forAll genNumBits $ \n ->
    forAll (genIndices n) $ \indices ->
      let strayBit = 6 - (n - 1) `rem` 8
          bytes = toBytes (fromIndicesOrFail n indices)
       in (strayBit >= 0) ==>
            mkBitmapMaybe n (init bytes <> [last bytes `setBit` strayBit]) === Nothing

-- | 'NEBitmap.mkNonEmptyBitmap' rejects a byte array of the wrong length.
prop_mkNonEmptyBitmapRejectsWrongLength :: Property
prop_mkNonEmptyBitmapRejectsWrongLength =
  forAll genNumBits $ \n ->
    forAll (genIndices n) $ \indices ->
      let bytes = toBytes (fromIndicesOrFail n indices)
       in (mkBitmapMaybe n (bytes <> [0x00]), mkBitmapMaybe n (drop 1 bytes))
            === (Nothing, Nothing)

-- | 'NEBitmap.mkNonEmptyBitmap' rejects a byte array with no bit set.
prop_mkNonEmptyBitmapRejectsNoBitSet :: Property
prop_mkNonEmptyBitmapRejectsNoBitSet =
  forAll genNumBits $ \n ->
    mkBitmapMaybe n (replicate ((n + 7) `div` 8) 0x00) === Nothing

-- * Generators

genNumBits :: Gen Int
genNumBits =
  choose (1, 10000)

genIndices :: Int -> Gen (NonEmpty Word16)
genIndices n = do
  numIndices <- choose (0, 100)
  (:|) <$> genIndex <*> vectorOf numIndices genIndex
 where
  genIndex = fromIntegral <$> choose (0, n - 1)

-- * Helpers

fromIndicesOrFail :: Int -> NonEmpty Word16 -> NonEmptyBitmap
fromIndicesOrFail n indices =
  case NEBitmap.fromIndices n indices of
    Just bm -> bm
    Nothing -> error $ "fromIndicesOrFail: indices out of range for " <> show n <> " bits"

mkBitmapMaybe :: Int -> [Word8] -> Maybe NonEmptyBitmap
mkBitmapMaybe n = NEBitmap.mkNonEmptyBitmap n . byteArrayFromList

toBytes :: NonEmptyBitmap -> [Word8]
toBytes = foldrByteArray (:) [] . NEBitmap.bitmapRawByteArray

-- | Assert that forcing this action throws an 'ErrorCall'.
assertErrorCall :: IO a -> Assertion
assertErrorCall action = do
  result <- try @ErrorCall action
  case result of
    Left _ -> pure ()
    Right _ -> assertFailure "expected an ErrorCall"
