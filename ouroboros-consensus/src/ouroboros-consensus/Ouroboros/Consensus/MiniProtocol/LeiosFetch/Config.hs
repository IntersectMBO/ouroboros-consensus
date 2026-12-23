-- | Limits shared by request admission and the network driver.
module Ouroboros.Consensus.MiniProtocol.LeiosFetch.Config
  ( LeiosFetchStaticEnv (..)
  , defaultLeiosFetchStaticEnv
  , validateLeiosFetchStaticEnv
  , maxOutstandingRequests
  , maxIngressBytes
  ) where

import Control.Monad (unless)
import Data.Word (Word32, Word64)
import Ouroboros.Consensus.Leios.Types (BytesSize, maxEndorserBlockBytesSize)
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type
  ( leiosBlockMessageOverhead
  , maxLeiosTxsRequestBytesSize
  )

-- | Node-local tuning. TX payload and body limits are independent
-- budgets shared across all EBs offered by one peer. The wire limits
-- constrain the settings accepted by 'validateLeiosFetchStaticEnv'.
data LeiosFetchStaticEnv = MkLeiosFetchStaticEnv
  { maxRequestedBytesSizePerPeer :: BytesSize
  -- ^ Outstanding queued/sent TX payload bytes at an ordinary peer.
  , maxRequestedBytesSizePerBigLedgerPeer :: BytesSize
  -- ^ TX credit for a big-ledger peer. Neither limit includes EB bodies.
  , maxJobBytesSize :: BytesSize
  -- ^ Pack whole transactions up to this many bytes. A larger transaction
  -- forms a job by itself and must still fit the peer's credit.
  , maxBodiesPerPeer :: !Word32
  -- ^ Outstanding body requests across EBs, independently of TX payload.
  , minimumServiceRate :: !Word32
  -- ^ Requested payload service benchmark in bits per second.
  , maxJobTxCount :: Int
  -- ^ Maximum transactions in a job, at most 20,000 even for zero-byte references.
  }
  deriving (Eq, Show)

defaultLeiosFetchStaticEnv :: LeiosFetchStaticEnv
defaultLeiosFetchStaticEnv =
  MkLeiosFetchStaticEnv
    { maxRequestedBytesSizePerPeer = 262144
    , maxRequestedBytesSizePerBigLedgerPeer = 262144
    , maxJobBytesSize = 20000
    , maxBodiesPerPeer = 4
    , minimumServiceRate = 300000
    , maxJobTxCount = 20000
    }

-- | Physical queued/sent requests, including zero-byte TX jobs. The actual
-- wire pipeline uses this same bound; there is no second policy depth knob.
maxOutstandingRequests :: Int
maxOutstandingRequests = 150

-- | Existing initiator allowance before the mux safety margin. Include
-- replies to all outstanding requests and their framing in the check.
maxIngressBytes :: Word64
maxIngressBytes = 60000000

-- | Check before starting the kernel. Widen before multiplying. Even if
-- every reference claims zero bytes, reserve space for its CBOR overhead.
validateLeiosFetchStaticEnv :: Word64 -> LeiosFetchStaticEnv -> Either String LeiosFetchStaticEnv
validateLeiosFetchStaticEnv ingress c = do
  unless (maxJobBytesSize c > 0 && maxJobBytesSize c <= maxLeiosTxsRequestBytesSize) $
    Left "LeiosFetch job target must be in 1..500000 bytes"
  -- Allow room for a single 32 KiB transaction even with a small packing
  -- target. The slot's actual bound is checked when its EB arrives.
  unless
    ( all
        (>= max 32768 (maxJobBytesSize c))
        [maxRequestedBytesSizePerPeer c, maxRequestedBytesSizePerBigLedgerPeer c]
    )
    $ Left "LeiosFetch peer credit must hold the job target and a 32768-byte transaction"
  unless (maxBodiesPerPeer c > 0 && maxBodiesPerPeer c <= 32767) $
    Left "LeiosFetch body count must be in 1..32767"
  unless (maxJobTxCount c > 0 && maxJobTxCount c <= 20000) $
    Left "LeiosFetch job transaction count must be in 1..20000"
  let bodyMax = fromIntegral maxEndorserBlockBytesSize :: Word64
  unless
    ( minimumServiceRate c > 0
        && 8 * fromIntegral bodyMax / fromIntegral (minimumServiceRate c) + 0.5 < (60 :: Rational)
    )
    $ Left "LeiosFetch service allowance must fit within the 60-second driver guard"
  let bodyBytes = fromIntegral (maxBodiesPerPeer c) * (bodyMax + fromIntegral leiosBlockMessageOverhead)
      txBytes = fromIntegral (max (maxRequestedBytesSizePerPeer c) (maxRequestedBytesSizePerBigLedgerPeer c))
      framing = fromIntegral maxOutstandingRequests * (12 * fromIntegral (maxJobTxCount c) + 32)
  unless (bodyBytes + txBytes + framing <= ingress) $
    Left "LeiosFetch outstanding replies exceed the mux ingress limit"
  pure c
