{-# LANGUAGE OverloadedStrings #-}

module SummarySpec (spec) where

import Card
import Data.Aeson
import qualified Data.Map as Map
import GameState
import Player
import PlayerView
import GameAction
import SixtyThree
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

-- | A game whose rounds so far have left the teams on the given scores.
scored :: Integer -> Integer -> GameState
scored odds evens = initialGameState {previousRounds = [roundWith (PlayerOne, 0) odds evens]}

-- | The last card of a round has been played. PlayerOne bid 25 and took no
-- tricks, so finishing it costs teams one/three 25 points.
lastCardPlayed :: Integer -> Integer -> GameState
lastCardPlayed odds evens =
  (scored odds evens) {currentBid = Just (PlayerOne, 25), trump = Just Spades}

confirmAll :: GameState -> GameState
confirmAll state = foldl (\s player -> reducer s (player, Confirm)) state players

spec :: Spec
spec = do
  describe "the winner" $ do
    it "is nobody while both teams are under 200" $
      getWinner (scored 199 180) `shouldBe` Nothing

    it "is the only team to reach 200" $ do
      getWinner (scored 200 180) `shouldBe` Just TeamOneThree
      getWinner (scored (-30) 200) `shouldBe` Just TeamTwoFour

    it "is the higher score when both teams reach 200" $ do
      getWinner (scored 210 205) `shouldBe` Just TeamOneThree
      getWinner (scored 205 210) `shouldBe` Just TeamTwoFour

    it "is nobody, and the game goes on, while the teams are tied at 200 or more" $ do
      getWinner (scored 210 210) `shouldBe` Nothing
      getGameOver (scored 210 210) `shouldBe` False

    it "deals another round when a round ends in a tie at 200 or more" $ do
      let next = confirmAll (maybeFinishRound (lastCardPlayed 235 210))
      getTotalScore next `shouldBe` (210, 210)
      map (length . (`getHand` next)) players `shouldBe` [12, 12, 12, 12]

    it "deals no more once a round ends with one team ahead" $ do
      let next = maybeFinishRound (lastCardPlayed 230 210)
      getWinner next `shouldBe` Just TeamTwoFour
      map (length . (`getHand` next)) players `shouldBe` [0, 0, 0, 0]
      confirmAll next `shouldBe` next

    it "shows the round that ends the game, with nobody left to confirm" $ do
      let next = maybeFinishRound (lastCardPlayed 230 210)
      summaryFinishedRound (summarize next)
        `shouldBe` Just (FinishedRound (-25, 0) [])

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
      summarize initialGameState `shouldBe` Summary (0, 0) Nothing Nothing Nothing

    it "totals the score of each team" $ do
      let state = initialGameState {previousRounds = [roundWith (PlayerOne, 25) 40 23, roundWith (PlayerTwo, 30) 40 23]}
      summaryTeamScores (summarize state) `shouldBe` (80, -7)

    it "names the winning team once the game is over" $ do
      let state = initialGameState {previousRounds = replicate 4 (roundWith (PlayerOne, 25) 50 13)}
      summaryWinner (summarize state) `shouldBe` Just TeamOneThree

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
                "winner" .= Null,
                "trick" .= object ["takenBy" .= ("PlayerTwo" :: String), "trickPoints" .= (40 :: Int)],
                "finishedRound" .= Null
              ]
          )
