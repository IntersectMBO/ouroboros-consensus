{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Temporary hack for retrieving BLS keys from the environment.
--
-- * Our private key can be read directly from the value of the environment
-- variable 'PERAS_PRIVATE_KEY'.
--
-- * Public keys from all nodes (including oneself) can be read from a JSON file
-- specified in the environment variable 'PERAS_PUBLIC_KEYS_FILE'.
--
-- NOTE: keys read using this module always have the "TESTNET" scope.
--
-- WARNING: this is a temporary hack for testing purposes, and should not be
-- used under any circumstances in production. This will be replaced with proper
-- on-chain key registration in the future.
module Ouroboros.Consensus.Peras.Crypto.BLS.Unsafe
  ( unsafePerasBLSPrivateKeyFromEnv
  , unsafeExtendPerasStakeDistrWithPublicKeysFromEnv
  , unsafePerasBLSPublicKeysFromEnv
  ) where

import Cardano.Ledger.State (IndividualPoolStake (..), PoolDistr (..))
import Data.Aeson (eitherDecodeFileStrict')
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BSC
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.String (IsString (..))
import qualified Data.Text as Text
import qualified Ouroboros.Consensus.Committee.Crypto.BLS as BLS
import Ouroboros.Consensus.Committee.Types (LedgerStake (..), PoolId (..))
import Ouroboros.Consensus.Peras.Crypto.BLS (PerasPrivateKey (..), PerasPublicKey (..))
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

keyScope :: BLS.KeyScope
keyScope = "TESTNET"

-- | Read a private key from the environment variable 'PERAS_PRIVATE_KEY'
unsafePerasBLSPrivateKeyFromEnv :: Either String PerasPrivateKey
unsafePerasBLSPrivateKeyFromEnv =
  unsafePerformIO $
    lookupEnv envVar >>= \case
      Nothing ->
        pure $ Left $ "Environment variable " <> envVar <> " not set."
      Just rawKey ->
        pure $ decodeKey rawKey
 where
  envVar =
    "PERAS_PRIVATE_KEY"

  decodeKey key =
    case B16.decode (fromString key) of
      Left msg ->
        Left $ "Invalid private key format: " <> msg
      Right keyBytes -> do
        case BLS.rawDeserialisePrivateKey keyScope keyBytes of
          Nothing -> do
            Left $ "Invalid private key format: " <> key
          Just sk -> do
            Right $ PerasPrivateKey sk
{-# NOINLINE unsafePerasBLSPrivateKeyFromEnv #-}

-- | Extend a given 'PoolDistr' with the corresponding BLS public keys for each
-- pool retrieved from the JSON file specified in the environment variable
-- 'PERAS_PUBLIC_KEY_FILE'.
--
-- WARNING: this is a temporary hack for testing purposes, and should not be
-- used under any circumstances in production. This will be replaced with proper
-- on-chain key registration in the future.
unsafeExtendPerasStakeDistrWithPublicKeysFromEnv ::
  PoolDistr ->
  Either
    String
    (Map PoolId (LedgerStake, PerasPublicKey))
unsafeExtendPerasStakeDistrWithPublicKeysFromEnv poolDistr = do
  publicKeys <- unsafePerasBLSPublicKeysFromEnv -- uses 'unsafePerformIO'
  Map.traverseWithKey
    ( \poolId stake -> do
        let ledgerStake =
              LedgerStake (individualPoolStake stake)
        case Map.lookup poolId publicKeys of
          Nothing ->
            Left ("Public key not found for pool: " <> show poolId)
          Just publicKey ->
            Right (ledgerStake, publicKey)
    )
    . Map.mapKeysMonotonic PoolId
    . unPoolDistr
    $ poolDistr

-- | Retrieve the BLS public keys for the Peras committee members from a JSON
-- file specified in the environment variable 'PERAS_PUBLIC_KEYS_FILE'.
--
-- WARNING: this is a temporary hack for testing purposes, and should not be
-- used under any circumstances in production. This will be replaced with proper
-- on-chain key registration in the future.
unsafePerasBLSPublicKeysFromEnv :: Either String (Map PoolId PerasPublicKey)
unsafePerasBLSPublicKeysFromEnv =
  unsafePerformIO $
    lookupEnv envVar >>= \case
      Nothing -> do
        pure $ Left $ "Environment variable " <> envVar <> " not set."
      Just keysFile -> do
        eitherDecodeFileStrict' keysFile >>= \case
          Left err -> do
            pure $ Left $ "Failed to parse public keys from file: " <> err
          Right rawKeys -> do
            pure $ traverse decodeKey (Map.mapKeysMonotonic PoolId rawKeys)
 where
  envVar =
    "PERAS_PUBLIC_KEYS_FILE"

  decodeKey obj = do
    privateKeyHex <- case KeyMap.lookup "private_key" obj of
      Just (Aeson.String privateKeyHex) -> pure privateKeyHex
      _ -> Left $ "Failed to get Peras BLS private key"

    privateKeyBytes <- case B16.decode (BSC.pack $ Text.unpack privateKeyHex) of
      Left err -> Left $ "Failed to decode Peras BLS private key: " <> err
      Right bytes -> pure bytes

    privateKey <- case BLS.rawDeserialisePrivateKey keyScope privateKeyBytes of
      Nothing -> Left $ "Failed to parse Peras BLS private key"
      Just sk -> pure sk

    let publicKeyBytes = BLS.derivePublicKey privateKey
    pure $ PerasPublicKey publicKeyBytes
{-# NOINLINE unsafePerasBLSPublicKeysFromEnv #-}
