{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module GameState where

import Card
import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map as Map
import GHC.Generics
import Player
import System.Random
import System.Random.Internal
import qualified System.Random.SplitMix as SM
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
    playersByConnId :: Map.Map String Player,
    g :: StdGen
  }
  deriving (Eq, Generic, Show)

instance ToJSON StdGen where
  toJSON stdGen = case SM.unseedSMGen (unStdGen stdGen) of
                    (seed, gamma)  -> object ["type" .= ("SMGen":: String), "payload" .= object ["seed" .= seed, "gamma" .= gamma]]

-- | What the clients are told about the state so that they do not have to know
-- the scoring rules. It is derived whenever the state is sent, never stored.
data Summary = Summary
  { -- | Players one and three, then players two and four.
    summaryTeamScores :: (Integer, Integer),
    summaryGameOver :: Bool,
    -- | The trick just finished, until the next one is led.
    summaryTrick :: Maybe TrickSummary
  }
  deriving (Eq, Generic, Show)

data TrickSummary = TrickSummary
  { takenBy :: Player,
    trickPoints :: Integer
  }
  deriving (Eq, Generic, Show, ToJSON)

instance ToJSON Summary where
  toJSON summary =
    object
      [ "teamScores" .= summaryTeamScores summary,
        "gameOver" .= summaryGameOver summary,
        "trick" .= summaryTrick summary
      ]

-- | The fields of the state, plus its summary.
instance ToJSON GameState where
  toJSON state = case genericToJSON defaultOptions state of
    Object fields -> Object (KeyMap.insert "summary" (toJSON (summarize state)) fields)
    other -> other

summarize :: GameState -> Summary
summarize state =
  Summary
    { summaryTeamScores = getTotalScore state,
      summaryGameOver = getGameOver state,
      summaryTrick = getFinishedTrick state
    }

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
getBiddingComplete state =
  Just 126 == fmap snd (getBid state)
    || 3 == length (filter id $ Map.elems (bidPassed state))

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
getGameOver state = teamOddScore >= 200 || teamEvenScore >= 200
  where
    (teamOddScore, teamEvenScore) = getTotalScore state
