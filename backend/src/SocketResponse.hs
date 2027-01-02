{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module SocketResponse where

import Data.Aeson
import qualified Data.Map as Map
import GHC.Generics
import Seat
import Token

data SocketResponse a
  = ErrorResponse String
  | IdentifyConnection String
  | -- | `departed` is as for `PlayerLeftRoom`, for those who come later.
    JoinedRoom {roomId :: String, playerNamesById :: Map.Map String String, departed :: [Departure]}
  | PlayerJoinedRoom {connId :: String, name :: String}
  | PlayerNameChanged {connId :: String, name :: String}
  | State a
  | SessionToken Token
  | Resumed (Snapshot a)
  | ResumeRejected
  | SessionTakenOver
  | -- | Someone is no longer in the room. `departed` is everyone who has given
    -- up a seat in its game, which is frozen if there is anyone.
    PlayerLeftRoom {connId :: String, departed :: [Departure]}
  | -- | The receiver is out of the room it asked to leave.
    LeftRoom
  | -- | Who is in each seat of the receiver's room, in seat order.
    SeatsChanged {seats :: [Seat]}
  | -- | The members of the receiver's room who are shown as disconnected.
    ConnectionsChanged {disconnected :: [String]}
  deriving (Eq, Generic, Show)

-- | A player who gave up their seat, by the name they had then.
data Departure = Departure
  { departureConnId :: String,
    departureName :: String
  }
  deriving (Eq, Show)

instance ToJSON Departure where
  toJSON departure =
    object
      [ "connId" .= departureConnId departure,
        "name" .= departureName departure
      ]

-- | Everything a page needs to redraw its screen after rejoining.
data Snapshot a = Snapshot
  { snapshotConnId :: String,
    snapshotRoomId :: Maybe String,
    snapshotPlayerNames :: Map.Map String String,
    snapshotState :: Maybe a,
    snapshotDeparted :: [Departure],
    -- | Empty outside a room.
    snapshotSeats :: [Seat]
  }
  deriving (Eq, Show)

instance ToJSON a => ToJSON (Snapshot a) where
  toJSON snapshot =
    object
      [ "connId" .= snapshotConnId snapshot,
        "roomId" .= snapshotRoomId snapshot,
        "playerNamesById" .= snapshotPlayerNames snapshot,
        "state" .= snapshotState snapshot,
        "departed" .= snapshotDeparted snapshot,
        "seats" .= snapshotSeats snapshot
      ]

socketResponseToJSONOptions :: Options
socketResponseToJSONOptions =
  defaultOptions
    { sumEncoding =
        TaggedObject
          { tagFieldName = "type",
            contentsFieldName = "payload"
          }
    }

instance ToJSON a => ToJSON (SocketResponse a) where
  toJSON = genericToJSON socketResponseToJSONOptions
  toEncoding = genericToEncoding socketResponseToJSONOptions
