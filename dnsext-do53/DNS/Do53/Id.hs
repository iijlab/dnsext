module DNS.Do53.Id (
    singleGenId,
)
where

import Crypto.Random (getRandomBytes)
import DNS.Types
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS

-- | An identifier which can not be predicted,
--   from the random number generator of the system.
singleGenId :: IO Identifier
singleGenId = BS.foldl' (\i w -> i `shiftL` 8 .|. fromIntegral w) 0 <$> (getRandomBytes 2 :: IO BS.ByteString)
