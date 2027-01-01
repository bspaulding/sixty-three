{-# LANGUAGE OverloadedStrings #-}

-- | What each connection is told of a game of sixty three.
module PlayerViewSpec (spec) where

import Card
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (for_)
import Data.List (sort)
import qualified Data.Map as Map
import GameState
import Player
import PlayerView
import Test.Hspec

-- | PlayerTwo has just taken a trick with the king of trump and the joker in it.
midRound :: GameState
midRound =
  initialGameState
    { trump = Just Spades,
      playerInControl = PlayerTwo,
      hands =
        Map.fromList
          [ (PlayerOne, [FaceCard Hearts Three]),
            (PlayerTwo, [FaceCard Diamonds Five, FaceCard Diamonds Six]),
            (PlayerThree, [FaceCard Clubs Nine, FaceCard Clubs Ten, FaceCard Clubs Jack]),
            (PlayerFour, [])
          ],
      kitty = [FaceCard Clubs Two],
      discarded = [FaceCard Spades Two],
      tricks =
        [ Map.fromList
            [ (PlayerOne, FaceCard Hearts Ace),
              (PlayerTwo, FaceCard Spades King),
              (PlayerThree, FaceCard Hearts Two),
              (PlayerFour, Joker)
            ]
        ],
      playersByConnId =
        Map.fromList
          [("conn-1", PlayerOne), ("conn-2", PlayerTwo), ("conn-3", PlayerThree), ("conn-4", PlayerFour)]
    }

encodedFields :: String -> GameState -> [String]
encodedFields connId state = case toJSON (viewFor connId state) of
  Object fields -> sort (map Key.toString (KeyMap.keys fields))
  _ -> []

spec :: Spec
spec = describe "viewFor" $ do
  it "shows each player their own hand and no other" $
    for_ (Map.toList (playersByConnId midRound)) $ \(connId, player) ->
      viewHands (viewFor connId midRound)
        `shouldBe` Map.singleton player (getHand player midRound)

  it "counts the cards in every hand" $
    viewHandSizes (viewFor "conn-1" midRound)
      `shouldBe` Map.fromList [(PlayerOne, 1), (PlayerTwo, 2), (PlayerThree, 3), (PlayerFour, 0)]

  it "shows no hands to a connection without a seat" $ do
    let view = viewFor "watcher" midRound
    viewHands view `shouldBe` Map.empty
    viewHandSizes view `shouldBe` viewHandSizes (viewFor "conn-1" midRound)

  -- A list of what is sent, so that a new field is not sent by accident.
  it "sends neither the kitty, the discards nor the random seed" $
    encodedFields "conn-1" midRound
      `shouldBe` sort
        [ "dealer",
          "currentBid",
          "bidPassed",
          "hands",
          "handSizes",
          "tricks",
          "playerInControl",
          "firstCardPlayed",
          "cardsInPlay",
          "trump",
          "previousRounds",
          "playersByConnId",
          "summary"
        ]

  it "summarizes the whole game, whoever is looking" $
    for_ ["conn-1", "conn-2", "watcher"] $ \connId ->
      viewSummary (viewFor connId midRound) `shouldBe` summarize midRound
