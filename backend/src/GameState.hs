{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module GameState where

import Card
import Confirmations
import Data.Aeson
import qualified Data.Map as Map
import Data.Maybe (isJust)
import GHC.Generics
import Player
import System.Random
import Util (safeHead)

-- lists of cards should probably be sets of cards
data GameState = GameState
  { dealer :: Player,
    currentBid :: Maybe (Player, Integer),
    bidPassed :: Map.Map Player Bool,
    hands :: Map.Map Player [Card],
    kitty :: [Card],
    tricks :: [Map.Map Player Card],
    playerInControl :: Player,
    firstCardPlayed :: Maybe Card,
    cardsInPlay :: Map.Map Player Card,
    discarded :: [Card],
    trump :: Maybe Suit,
    previousRounds :: [Round],
    -- | Present from the last card of a round until the next hand is dealt, and
    -- holds who has confirmed they are done looking at it, which after the last
    -- round of a game also means they want to play again. The round stays as it
    -- ended meanwhile. It is already in `previousRounds`.
    roundOver :: Maybe Confirmations,
    playersByConnId :: Map.Map String Player,
    g :: StdGen
  }
  deriving (Eq, Generic, Show)

-- | What the clients are told about the state so that they do not have to know
-- the scoring rules. It is derived whenever the state is sent, never stored.
-- The state itself has no JSON form: see `PlayerView` for what is sent.
data Summary = Summary
  { -- | Players one and three, then players two and four.
    summaryTeamScores :: (Integer, Integer),
    -- | Nobody until the game is over.
    summaryWinner :: Maybe Team,
    -- | The trick just finished, until the next one is led.
    summaryTrick :: Maybe TrickSummary,
    -- | The round on show between its last card and the next deal.
    summaryFinishedRound :: Maybe FinishedRound
  }
  deriving (Eq, Generic, Show)

data TrickSummary = TrickSummary
  { takenBy :: Player,
    trickPoints :: Integer
  }
  deriving (Eq, Generic, Show, ToJSON)

data FinishedRound = FinishedRound
  { -- | What the round was worth to players one and three, then two and four.
    finishedRoundScores :: (Integer, Integer),
    -- | Who has yet to agree to the next hand, or to play again if the round
    -- ended the game.
    finishedStillToConfirm :: [Player]
  }
  deriving (Eq, Generic, Show)

instance ToJSON FinishedRound where
  toJSON finished =
    object
      [ "roundScores" .= finishedRoundScores finished,
        "stillToConfirm" .= finishedStillToConfirm finished
      ]

instance ToJSON Summary where
  toJSON summary =
    object
      [ "teamScores" .= summaryTeamScores summary,
        "winner" .= summaryWinner summary,
        "trick" .= summaryTrick summary,
        "finishedRound" .= summaryFinishedRound summary
      ]

summarize :: GameState -> Summary
summarize state =
  Summary
    { summaryTeamScores = getTotalScore state,
      summaryWinner = getWinner state,
      summaryTrick = getFinishedTrick state,
      summaryFinishedRound = getFinishedRound state
    }

getFinishedRound :: GameState -> Maybe FinishedRound
getFinishedRound state =
  describe <$> roundOver state <*> getLastRound state
  where
    describe confirmations scored =
      FinishedRound (calcRoundScore scored) (unconfirmed confirmations)

-- A finished trick is still on show while no card has been played to the next.
-- Its winner was given the lead, so is read from there: stored tricks do not
-- record the led card, which decides a trick with no trump in it.
getFinishedTrick :: GameState -> Maybe TrickSummary
getFinishedTrick state
  | Map.null (cardsInPlay state) = score <$> trump state <*> safeHead (tricks state)
  | otherwise = Nothing
  where
    score trumpSuit = TrickSummary (playerInControl state) . sum . map (cardScore trumpSuit) . Map.elems

type Round = ((Player, Integer), Map.Map Player Integer)

initialGameState :: GameState
initialGameState =
  GameState
    { dealer = PlayerFour,
      currentBid = Nothing,
      bidPassed = Map.empty,
      hands = Map.empty,
      kitty = [],
      tricks = [],
      playerInControl = PlayerOne,
      firstCardPlayed = Nothing,
      cardsInPlay = Map.empty,
      discarded = [],
      trump = Nothing,
      previousRounds = [],
      roundOver = Nothing,
      playersByConnId = Map.empty,
      g = mkStdGen 0
    }

-- selectors

getPlayer :: GameState -> String -> Maybe Player
getPlayer state connId = Map.lookup connId (playersByConnId state)

getDealer :: GameState -> Player
getDealer = dealer

getBid :: GameState -> Maybe (Player, Integer)
getBid = currentBid

getCurrentPlayer :: GameState -> Player
getCurrentPlayer = playerInControl

getBiddingComplete :: GameState -> Bool
getBiddingComplete state = biddingComplete (getBid state) (bidPassed state)

-- | The auction's end, from what everyone at the table can see of it.
biddingComplete :: Maybe (Player, Integer) -> Map.Map Player Bool -> Bool
biddingComplete bid passed =
  Just 126 == fmap snd bid
    || 3 == length (filter id $ Map.elems passed)

getKitty :: GameState -> [Card]
getKitty = kitty

getHand :: Player -> GameState -> [Card]
getHand player state =
  Map.findWithDefault [] player (hands state)

getCardInPlay :: Player -> GameState -> Maybe Card
getCardInPlay player state = Map.lookup player (cardsInPlay state)

getTricks :: GameState -> [Map.Map Player Card]
getTricks = tricks

getTrump :: GameState -> Maybe Suit
getTrump = trump

getAllPlayersDiscarded :: GameState -> Bool
getAllPlayersDiscarded state =
  all (<= 6) $ Map.elems $ Map.map length (hands state)

getLastRound :: GameState -> Maybe Round
getLastRound = safeHead . previousRounds

getTotalScore :: GameState -> (Integer, Integer)
getTotalScore state = calcTotalScore (previousRounds state)

calcTotalScore :: [Round] -> (Integer, Integer)
calcTotalScore rounds = (teamOdd, teamEven)
  where
    roundScores = map calcRoundScore rounds
    addTuples (a1, b1) (a2, b2) = (a1 + a2, b1 + b2)
    (teamOdd, teamEven) = foldl addTuples (0, 0) roundScores

calcRoundScore :: Round -> (Integer, Integer)
calcRoundScore ((bidder, bid), scores) =
  (teamScore (PlayerOne, PlayerThree), teamScore (PlayerTwo, PlayerFour))
  where
    teamScore (first, second)
      | bidder == first || bidder == second = biddingTeamScore bid points
      | otherwise = points
      where
        points = Map.findWithDefault 0 first scores + Map.findWithDefault 0 second scores

-- Double 63 is double the stakes: the bidding team wins 126 by taking all 63
-- points, and loses 126 otherwise.
biddingTeamScore :: Integer -> Integer -> Integer
biddingTeamScore bid points
  | bid == 126 = if points == 63 then bid else - bid
  | points < bid = - bid
  | otherwise = points

getGameOver :: GameState -> Bool
getGameOver = isJust . getWinner

getWinner :: GameState -> Maybe Team
getWinner = winnerOf . getTotalScore

winningScore :: Integer
winningScore = 200

-- A team wins by reaching the winning score and being ahead. Teams tied there
-- play on until one of them is.
winnerOf :: (Integer, Integer) -> Maybe Team
winnerOf (teamOdd, teamEven)
  | max teamOdd teamEven < winningScore || teamOdd == teamEven = Nothing
  | teamOdd > teamEven = Just TeamOneThree
  | otherwise = Just TeamTwoFour
