{-# LANGUAGE DeriveGeneric #-}

module SocketRequest where

import Data.Aeson
import GHC.Generics
import Token

data SocketRequest a
  = CreateRoom
  | JoinRoom String
  | SetPlayerName String
  | InitRoom String
  | -- | Gives up a seat in the named room for good.
    LeaveRoom String
  | -- | Exchanges two seats, before the game starts.
    SwapSeats SwapRequest
  | GameAction a
  | Resume ResumeRequest
  deriving (Eq, Generic, Show)

-- | Names two seats of a room, numbered from one.
data SwapRequest = SwapRequest
  { roomCode :: String,
    seat :: Int,
    otherSeat :: Int
  }
  deriving (Eq, Generic, Show)

instance ToJSON SwapRequest

instance FromJSON SwapRequest

-- | Asks to take over the connection that the token was issued to.
data ResumeRequest = ResumeRequest
  { token :: Token,
    -- | Identifies the page, which keeps it across its own reconnects.
    tabId :: String,
    -- | False for a newly loaded page, which always wins. True for a page that
    -- has lost its socket, which must not win back a seat another page took.
    reconnect :: Bool
  }
  deriving (Eq, Generic, Show)

instance ToJSON ResumeRequest

instance FromJSON ResumeRequest

options :: Options
options =
  defaultOptions
    { sumEncoding =
        TaggedObject
          { tagFieldName = "type",
            contentsFieldName = "payload"
          }
    }

instance ToJSON a => ToJSON (SocketRequest a) where
  toJSON = genericToJSON options

instance FromJSON a => FromJSON (SocketRequest a) where
  parseJSON = genericParseJSON options
