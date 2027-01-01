{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module SocketResponse where

import Data.Aeson
import qualified Data.Map as Map
import GHC.Generics
import Token

data SocketResponse a
  = ErrorResponse String
  | IdentifyConnection String
  | JoinedRoom {roomId :: String, playerNamesById :: Map.Map String String}
  | PlayerJoinedRoom {connId :: String, name :: String}
  | PlayerNameChanged {connId :: String, name :: String}
  | State a
  | SessionToken Token
  | Resumed (Snapshot a)
  | ResumeRejected
  | SessionTakenOver
  deriving (Eq, Generic, Show)

-- | Everything a page needs to redraw its screen after rejoining.
data Snapshot a = Snapshot
  { snapshotConnId :: String,
    snapshotRoomId :: Maybe String,
    snapshotPlayerNames :: Map.Map String String,
    snapshotState :: Maybe a
  }
  deriving (Eq, Show)

instance ToJSON a => ToJSON (Snapshot a) where
  toJSON snapshot =
    object
      [ "connId" .= snapshotConnId snapshot,
        "roomId" .= snapshotRoomId snapshot,
        "playerNamesById" .= snapshotPlayerNames snapshot,
        "state" .= snapshotState snapshot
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
