{-# LANGUAGE OverloadedStrings #-}

module SummarySpec (spec) where

import Card
import Data.Aeson
import qualified Data.Map as Map
import GameState
import Player
import PlayerView
import Test.Hspec

-- | A round in which teams one/three and two/four took the given points.
roundWith :: (Player, Integer) -> Integer -> Integer -> Round
roundWith bid odds evens = (bid, Map.fromList [(PlayerOne, odds), (PlayerTwo, evens)])

-- | PlayerTwo has just taken a trick with the king of trump and the joker in it.
trickTaken :: GameState
trickTaken =
  initialGameState
    { trump = Just Spades,
      playerInControl = PlayerTwo,
      tricks =
        [ Map.fromList
            [ (PlayerOne, FaceCard Hearts Ace),
              (PlayerTwo, FaceCard Spades King),
              (PlayerThree, FaceCard Hearts Two),
              (PlayerFour, Joker)
            ]
        ]
    }

spec :: Spec
spec = do
  describe "double 63" $ do
    it "scores the bidding team double when it takes all 63 points" $ do
      calcTotalScore [roundWith (PlayerOne, 126) 63 0] `shouldBe` (126, 0)
      calcTotalScore [roundWith (PlayerTwo, 126) 0 63] `shouldBe` (0, 126)

    it "takes double the stakes from a bidding team that misses any points" $ do
      calcTotalScore [roundWith (PlayerOne, 126) 62 1] `shouldBe` (-126, 1)
      calcTotalScore [roundWith (PlayerTwo, 126) 15 48] `shouldBe` (15, -126)

    it "ends the game once the doubled points reach 200" $ do
      let won = roundWith (PlayerOne, 126) 63 0
      getGameOver initialGameState {previousRounds = [won]} `shouldBe` False
      getGameOver initialGameState {previousRounds = [won, won]} `shouldBe` True

  describe "summarize" $ do
    it "starts at no score, no winner and a game in progress" $
      summarize initialGameState `shouldBe` Summary (0, 0) False Nothing

    it "totals the score of each team" $ do
      let state = initialGameState {previousRounds = [roundWith (PlayerOne, 25) 40 23, roundWith (PlayerTwo, 30) 40 23]}
      summaryTeamScores (summarize state) `shouldBe` (80, -7)

    it "reports the game over once a team reaches 200" $ do
      let state = initialGameState {previousRounds = replicate 4 (roundWith (PlayerOne, 25) 50 13)}
      summaryGameOver (summarize state) `shouldBe` True

    it "gives a finished trick to the player in control, with its points" $
      summaryTrick (summarize trickTaken) `shouldBe` Just (TrickSummary PlayerTwo 40)

    it "reports no trick once the next one has been led" $
      summaryTrick (summarize trickTaken {cardsInPlay = Map.fromList [(PlayerTwo, Joker)]})
        `shouldBe` Nothing

  describe "state JSON" $
    it "carries the summary alongside a view of the state" $ do
      let summary = decode (encode (viewFor "watcher" trickTaken)) >>= Map.lookup ("summary" :: String)
      summary
        `shouldBe` Just
          ( object
              [ "teamScores" .= [0 :: Int, 0],
                "gameOver" .= False,
                "trick" .= object ["takenBy" .= ("PlayerTwo" :: String), "trickPoints" .= (40 :: Int)]
              ]
          )
