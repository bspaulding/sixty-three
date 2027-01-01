{-# LANGUAGE DeriveGeneric #-}

module Player where

import Data.Aeson
import GHC.Generics

data Player = PlayerOne | PlayerTwo | PlayerThree | PlayerFour
  deriving (Bounded, Enum, Eq, Generic, Ord, Show)

instance ToJSON Player

instance ToJSONKey Player

instance FromJSON Player

-- | Partners sit opposite each other: players one and three, then two and four.
data Team = TeamOneThree | TeamTwoFour
  deriving (Eq, Generic, Show)

instance ToJSON Team
