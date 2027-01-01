{-# LANGUAGE OverloadedStrings #-}

-- | What one connection is told of a game. The full state is never sent: it
-- holds everyone's cards, the kitty, the discards and the random seed.
module PlayerView
  ( PlayerView (..),
    viewFor,
  )
where

import Card
import Data.Aeson
import qualified Data.Map as Map
import GameState
import Player

data PlayerView = PlayerView
  { viewDealer :: Player,
    viewCurrentBid :: Maybe (Player, Integer),
    viewBidPassed :: Map.Map Player Bool,
    -- | Only the viewer's own hand; empty for a viewer without a seat.
    viewHands :: Map.Map Player [Card],
    -- | How many cards each player holds, which everyone may know.
    viewHandSizes :: Map.Map Player Int,
    viewTricks :: [Map.Map Player Card],
    viewPlayerInControl :: Player,
    viewFirstCardPlayed :: Maybe Card,
    viewCardsInPlay :: Map.Map Player Card,
    viewTrump :: Maybe Suit,
    viewPreviousRounds :: [Round],
    viewPlayersByConnId :: Map.Map String Player,
    -- | Derived from the full state.
    viewSummary :: Summary
  }
  deriving (Eq, Show)

viewFor :: String -> GameState -> PlayerView
viewFor connId state =
  PlayerView
    { viewDealer = dealer state,
      viewCurrentBid = currentBid state,
      viewBidPassed = bidPassed state,
      viewHands = maybe Map.empty ownHand (getPlayer state connId),
      viewHandSizes = Map.map length (hands state),
      viewTricks = tricks state,
      viewPlayerInControl = playerInControl state,
      viewFirstCardPlayed = firstCardPlayed state,
      viewCardsInPlay = cardsInPlay state,
      viewTrump = trump state,
      viewPreviousRounds = previousRounds state,
      viewPlayersByConnId = playersByConnId state,
      viewSummary = summarize state
    }
  where
    ownHand player = Map.filterWithKey (\seat _ -> seat == player) (hands state)

instance ToJSON PlayerView where
  toJSON view =
    object
      [ "dealer" .= viewDealer view,
        "currentBid" .= viewCurrentBid view,
        "bidPassed" .= viewBidPassed view,
        "hands" .= viewHands view,
        "handSizes" .= viewHandSizes view,
        "tricks" .= viewTricks view,
        "playerInControl" .= viewPlayerInControl view,
        "firstCardPlayed" .= viewFirstCardPlayed view,
        "cardsInPlay" .= viewCardsInPlay view,
        "trump" .= viewTrump view,
        "previousRounds" .= viewPreviousRounds view,
        "playersByConnId" .= viewPlayersByConnId view,
        "summary" .= viewSummary view
      ]
