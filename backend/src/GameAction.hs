{-# LANGUAGE DeriveGeneric #-}

module GameAction where

import Card
import Data.Aeson
import GHC.Generics

data GameAction
  = Deal
  | BidPass
  | Bid Integer
  | Play Card
  | PickTrump Suit
  | Discard [Card]
  | PassCards [Card]
  | -- | The player is done looking at the finished round.
    Confirm
  deriving (Eq, Generic, Show)

options :: Options
options = defaultOptions
  { sumEncoding =
      TaggedObject
        { tagFieldName = "type",
          contentsFieldName = "payload"
        }
  }

instance ToJSON GameAction where
  toJSON = genericToJSON options

instance FromJSON GameAction where
  parseJSON = genericParseJSON options

isDiscardOrPassCards :: GameAction -> Bool
isDiscardOrPassCards (Discard _) = True
isDiscardOrPassCards (PassCards _) = True
isDiscardOrPassCards _ = False

