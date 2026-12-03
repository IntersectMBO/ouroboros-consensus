-- | A Leios committee of four equal seats that needs half the weight, and the
-- certificates its seats make.
module Test.Consensus.Leios.Committee
  ( certOf
  , testCommittee
  , testQuorumStakeThreshold
  ) where

import Cardano.Crypto.DSIGN.Class
  ( genKeyDSIGN
  , signDSIGN
  )
import Cardano.Crypto.Leios
  ( LeiosCert
  , LeiosCommittee (..)
  , LeiosSeat (..)
  , LeiosSeatId (..)
  , LeiosSigningKey
  , aggregateLeiosCert
  , deriveLeiosVerificationKey
  )
import Cardano.Crypto.Seed (mkSeedFromBytes)
import Cardano.Ledger.BaseTypes (UnitInterval, boundRational)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Maybe.Strict (StrictMaybe (..))
import qualified Data.Vector.Strict as V
import Data.Word (Word16)
import Ouroboros.Consensus.Leios.Types (RankingBlockHash)

signingKeys :: [LeiosSigningKey]
signingKeys = [genKeyDSIGN (mkSeedFromBytes (BS.replicate 32 i)) | i <- [0 .. 3]]

testCommittee :: LeiosCommittee
testCommittee =
  LeiosCommittee $
    V.fromList
      [ LeiosSeat (1 / 4) (SJust (deriveLeiosVerificationKey sk))
      | sk <- signingKeys
      ]

testQuorumStakeThreshold :: UnitInterval
testQuorumStakeThreshold =
  fromMaybe (error "not a unit interval") (boundRational (1 / 2))

-- | The certificate the given seats make of the given announcing block.
certOf :: RankingBlockHash -> [Word16] -> LeiosCert
certOf rbHash seats =
  either (error . show) id $
    aggregateLeiosCert testCommittee $
      Map.fromList
        [ (LeiosSeatId seat, signDSIGN () rbHash sk)
        | (seat, sk) <- zip [0 ..] signingKeys
        , seat `elem` seats
        ]
