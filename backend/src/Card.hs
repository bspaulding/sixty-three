{-# LANGUAGE DeriveGeneric #-}

module Card where

import Data.Aeson
import GHC.Generics

data Suit = Hearts | Diamonds | Clubs | Spades
  deriving (Enum, Eq, Generic, Ord, Show)

instance ToJSON Suit where
instance FromJSON Suit where

data Face = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace
  deriving (Enum, Eq, Generic, Show)

instance ToJSON Face where
instance FromJSON Face where

rank :: Face -> Integer
rank f = case f of
  Two -> 2
  Three -> 3
  Four -> 4
  Five -> 5
  Six -> 6
  Seven -> 7
  Eight -> 8
  Nine -> 9
  Ten -> 10
  Jack -> 11
  Queen -> 12
  King -> 13
  Ace -> 14

instance Ord Face where
  compare a b = compare (rank a) (rank b)

data Card = FaceCard Suit Face | Joker
  deriving (Eq, Generic, Ord, Show)

instance ToJSON Card where
instance FromJSON Card where

oppositeTrump :: Suit -> Suit
oppositeTrump s =
  case s of
    Hearts -> Diamonds
    Diamonds -> Hearts
    Spades -> Clubs
    Clubs -> Spades

cardScore :: Suit -> Card -> Integer
cardScore trumpSuit card =
  case card of
    FaceCard suit face ->
      case (suit == trumpSuit, suit == oppositeTrump trumpSuit, face) of
        (True, False, Ace) -> 1
        (True, False, King) -> 25
        (True, False, Jack) -> 1
        (True, False, Ten) -> 1
        (True, False, Nine) -> 9
        (True, False, Five) -> 5
        (False, True, Five) -> 5
        (True, False, Two) -> 1
        _ -> 0
    Joker -> 15
