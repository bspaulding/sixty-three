-- | The secret that lets a browser take its seat back. Connection ids are sent
-- to the other players, so they cannot serve as proof of who is reconnecting.
module Token (Token (..), newToken) where

import Data.Aeson
import qualified Data.ByteString as ByteString
import System.Entropy (getEntropy)
import Text.Printf (printf)

newtype Token = Token String
  deriving (Eq, Ord)

-- | Redacted, so that printing a request or the server state never logs one.
instance Show Token where
  show _ = "<token>"

instance ToJSON Token where
  toJSON (Token token) = toJSON token

instance FromJSON Token where
  parseJSON = fmap Token . parseJSON

-- | 256 bits from the operating system. The generators in System.Random are
-- predictable, so must not be used here.
newToken :: IO Token
newToken = Token . concatMap (printf "%02x") . ByteString.unpack <$> getEntropy 32
