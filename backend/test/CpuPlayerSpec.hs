{-# LANGUAGE OverloadedStrings #-}

-- | The computer player, which sees only its seat's view of the game.
module CpuPlayerSpec (spec) where

import Card
import Confirmations
import Control.Monad (foldM)
import CpuPlayer
import Data.List (find)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import GameAction
import GameState
import Player
import PlayerView
import SixtyThree
import SixtyThreeSpec (chooseBid, chooseTrump, legalPlays, shedOptions)
import System.Random (mkStdGen)
import Test.Hspec
import Test.QuickCheck hiding (Discard)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

-- Whole games
--
-- Any seat with something to do may move next, in any order, as the server
-- does not make seats which are shedding or confirming take turns.

type Mover = Player -> GameState -> Gen (Maybe GameAction)

seats :: Map.Map String Player
seats = Map.fromList (zip ["north", "east", "south", "west"] players)

connOf :: Player -> String
connOf player = maybe "" fst (find ((== player) . snd) (Map.toList seats))

cpuMove :: Player -> GameState -> Maybe GameAction
cpuMove seat = chooseMove seat . viewFor (connOf seat)

cpuMover :: Mover
cpuMover seat = pure . cpuMove seat

-- The random test player of the game's own specs, for one seat.
randomMover :: Mover
randomMover seat state
  | Just finished <- summaryFinishedRound (summarize state) =
    pure (if seat `elem` finishedStillToConfirm finished then Just Confirm else Nothing)
  | not (getBiddingComplete state) = onTurn (fmap snd <$> chooseBid state)
  | Nothing <- getTrump state = onTurn (fmap snd <$> chooseTrump state)
  | Just t <- getTrump state,
    length hand > 6 =
    Just <$> frequency (shedOptions t hand)
  | getAllPlayersDiscarded state = onTurn (Just . Play <$> elements (legalPlays state hand))
  | otherwise = pure Nothing
  where
    hand = getHand seat state
    onTurn move = if getCurrentPlayer state == seat then move else pure Nothing

-- The move must be accepted and must change something, or the game would stall.
apply :: GameState -> (Player, GameAction) -> Either String GameState
apply state move = case reducerSafe state move of
  Left err -> Left (show move <> " was rejected: " <> err <> " at " <> show state)
  Right moved
    | moved == state -> Left (show move <> " did nothing at " <> show state)
    | otherwise -> Right moved

-- Far more moves than a game takes.
moveLimit :: Int
moveLimit = 20000

-- Every move any seat offers is checked, then one of them is made.
playUntil :: (GameState -> Bool) -> (Player -> Mover) -> Int -> GameState -> Gen (Either String GameState)
playUntil done movers movesLeft state
  | done state = pure (Right state)
  | movesLeft == 0 = pure (Left ("the game did not end at " <> show state))
  | otherwise = do
    offered <- traverse (\seat -> fmap ((,) seat) <$> movers seat seat state) players
    case traverse (apply state) (catMaybes offered) of
      Left failure -> pure (Left failure)
      Right [] -> pure (Left ("nobody has a move at " <> show state))
      Right nexts -> elements nexts >>= playUntil done movers (movesLeft - 1)

-- A game from the first deal until someone has won, then on until everyone has
-- agreed to play again.
playGame :: (Player -> Mover) -> Int -> Either String (GameState, GameState)
playGame movers seed = unGen game (mkQCGen seed) 30
  where
    dealt = reducerSafe initialGameState {g = mkStdGen seed, playersByConnId = seats} (dealer initialGameState, Deal)
    game =
      either (pure . Left) (playUntil getGameOver movers moveLimit) dealt
        >>= either
          (pure . Left)
          (\won -> fmap ((,) won) <$> playUntil (isNothing . roundOver) movers moveLimit won)

teamOf :: Player -> Team
teamOf player
  | player `elem` [PlayerOne, PlayerThree] = TeamOneThree
  | otherwise = TeamTwoFour

cpuTeamWins :: Team -> Int -> Either String Bool
cpuTeamWins team seed = (== Just team) . getWinner . fst <$> playGame movers seed
  where
    movers seat = if teamOf seat == team then cpuMover else randomMover

-- Single moves
--
-- Each is set up as a whole state, of which the CPU is shown its view.

hearts :: [Face] -> [Card]
hearts = map (FaceCard Hearts)

spades :: [Face] -> [Card]
spades = map (FaceCard Spades)

clubs :: [Face] -> [Card]
clubs = map (FaceCard Clubs)

diamonds :: [Face] -> [Card]
diamonds = map (FaceCard Diamonds)

table :: [(Player, [Card])] -> GameState
table held =
  initialGameState
    { playersByConnId = seats,
      hands = Map.union (Map.fromList held) (Map.fromList [(p, clubs [Three]) | p <- players])
    }

-- | PlayerOne to bid with this hand.
bidding :: Maybe (Player, Integer) -> [Card] -> GameState
bidding bid hand = (table [(PlayerOne, hand)]) {currentBid = bid}

-- | PlayerOne has won the bidding.
wonBid :: [Card] -> GameState
wonBid hand =
  (table [(PlayerOne, hand)])
    { currentBid = Just (PlayerOne, 30),
      bidPassed = Map.fromList [(p, True) | p <- [PlayerTwo, PlayerThree, PlayerFour]]
    }

-- | Spades are trump, and PlayerOne has too many cards.
shedding :: [Card] -> GameState
shedding hand = (wonBid hand) {trump = Just Spades}

-- | Spades are trump, everyone has six cards or fewer, and PlayerFour is to
-- play, after these cards, the first of which was led. A trick has been taken.
toPlay :: [Card] -> [(Player, Card)] -> GameState
toPlay hand played =
  (wonBid [])
    { trump = Just Spades,
      hands = Map.fromList [(PlayerOne, clubs [Three]), (PlayerTwo, clubs [Four]), (PlayerThree, clubs [Six]), (PlayerFour, hand)],
      tricks = [Map.fromList (zip players (diamonds [Two, Three, Four, Six]))],
      cardsInPlay = Map.fromList played,
      firstCardPlayed = case played of
        (_, card) : _ -> Just card
        [] -> Nothing,
      playerInControl = PlayerFour
    }

-- The same at the very first lead, with nothing taken yet.
firstLead :: [Card] -> GameState
firstLead hand = (toPlay hand []) {tricks = []}

weakHand :: [Card]
weakHand = hearts [Three, Four] <> clubs [Six, Seven, Eight] <> diamonds [Six]

-- Worth every bid up to 63 in spades.
strongHand :: [Card]
strongHand = Joker : spades [Ace, King, Queen, Nine, Five, Four] <> weakHand

spec :: Spec
spec = describe "chooseMove" $ do
  describe "bidding" $ do
    it "opens at the least bid with a strong hand" $
      cpuMove PlayerOne (bidding Nothing strongHand) `shouldBe` Just (Bid 25)

    it "raises by the least allowed" $
      cpuMove PlayerOne (bidding (Just (PlayerTwo, 30)) strongHand) `shouldBe` Just (Bid 31)

    it "passes with a weak hand" $
      cpuMove PlayerOne (bidding Nothing weakHand) `shouldBe` Just BidPass

    it "bids only up to what the hand is likely to win" $ do
      let modest = spades [Ace, Queen, Four, Six] <> weakHand
      cpuMove PlayerOne (bidding (Just (PlayerTwo, 25)) modest) `shouldBe` Just (Bid 26)
      cpuMove PlayerOne (bidding (Just (PlayerTwo, 45)) modest) `shouldBe` Just BidPass

    it "never bids double 63" $
      cpuMove PlayerOne (bidding (Just (PlayerTwo, 63)) strongHand) `shouldBe` Just BidPass

    it "does not outbid its partner" $
      cpuMove PlayerOne (bidding (Just (PlayerThree, 30)) strongHand) `shouldBe` Just BidPass

    it "waits for its turn" $
      cpuMove PlayerTwo (bidding Nothing strongHand) `shouldBe` Nothing

  describe "trump" $ do
    it "picks its best suit" $
      cpuMove PlayerOne (wonBid (hearts [Ace, King, Nine, Four] <> spades [Two] <> clubs [Six]))
        `shouldBe` Just (PickTrump Hearts)

    it "is left to the bid winner" $
      cpuMove PlayerTwo (wonBid strongHand) `shouldBe` Nothing

  describe "shedding" $ do
    it "keeps its trump and high cards, discarding the rest" $
      cpuMove PlayerOne (shedding (spades [King, Four] <> hearts [Ace, Two, Three] <> clubs [Queen, Six, Seven] <> diamonds [King, Jack]))
        `shouldBe` Just (Discard (clubs [Seven, Six] <> hearts [Three, Two]))

    it "keeps point and high trump, discarding other excess trump" $
      cpuMove PlayerOne (shedding (spades [Three, Four, Ace, King, Queen, Eight, Seven, Two]))
        `shouldBe` Just (Discard (spades [Four, Three]))

    it "passes the points which do not fit to its partner, and never the joker" $
      cpuMove PlayerOne (shedding (Joker : clubs [Five] <> spades [Two, Ten, Jack, Ace, King, Nine, Five, Queen]))
        `shouldBe` Just (PassCards (spades [Jack, Ten, Two]))

    it "does not wait for a turn" $
      cpuMove PlayerOne (shedding (spades [King, Four] <> weakHand)) {playerInControl = PlayerTwo}
        `shouldBe` Just (Discard (hearts [Four, Three]))

  describe "playing" $ do
    it "waits until everyone has six cards" $ do
      let waiting = toPlay (spades [Ace]) []
      cpuMove PlayerFour waiting {hands = Map.insert PlayerTwo (take 7 strongHand) (hands waiting)}
        `shouldBe` Nothing

    it "waits for its turn" $
      cpuMove PlayerFour (toPlay (spades [Ace]) []) {playerInControl = PlayerOne} `shouldBe` Nothing

    it "leads the ace of trump" $
      cpuMove PlayerFour (toPlay (hearts [Two] <> spades [King, Ace]) [])
        `shouldBe` Just (Play (FaceCard Spades Ace))

    it "otherwise leads the card it will miss least" $
      cpuMove PlayerFour (toPlay (spades [King, Four] <> hearts [Queen, Three]) [])
        `shouldBe` Just (Play (FaceCard Hearts Three))

    it "leads trump to the first trick" $
      cpuMove PlayerFour (firstLead (spades [King, Four] <> hearts [Three]))
        `shouldBe` Just (Play (FaceCard Spades Four))

    -- PlayerTwo is PlayerFour's partner.
    it "feeds points to a winning partner" $
      cpuMove PlayerFour (toPlay (spades [Four, King, Nine]) [(PlayerTwo, FaceCard Spades Ace), (PlayerThree, FaceCard Spades Three)])
        `shouldBe` Just (Play (FaceCard Spades King))

    it "keeps points from opponents" $
      cpuMove PlayerFour (toPlay (spades [King, Four]) [(PlayerThree, FaceCard Spades Ace)])
        `shouldBe` Just (Play (FaceCard Spades Four))

    it "wins with the cheapest card that will do" $
      cpuMove PlayerFour (toPlay (spades [King, Queen, Jack, Three]) [(PlayerThree, FaceCard Spades Ten)])
        `shouldBe` Just (Play (FaceCard Spades Queen))

    it "follows trump when it is led" $
      cpuMove PlayerFour (toPlay (hearts [Two] <> spades [King]) [(PlayerThree, FaceCard Spades Ace)])
        `shouldBe` Just (Play (FaceCard Spades King))

    it "goes by the suit led in a trick without trump" $
      cpuMove PlayerFour (toPlay (clubs [Ace] <> hearts [Queen, Three]) [(PlayerOne, FaceCard Hearts Ten), (PlayerThree, FaceCard Clubs King)])
        `shouldBe` Just (Play (FaceCard Hearts Queen))

  describe "nothing to do" $ do
    let finished confirmed = (table []) {previousRounds = [((PlayerOne, 25), Map.empty)], roundOver = Just confirmed}

    it "confirms a finished round, once" $ do
      cpuMove PlayerTwo (finished noConfirmations) `shouldBe` Just Confirm
      cpuMove PlayerTwo (finished (fromMaybe noConfirmations (confirm PlayerTwo noConfirmations)))
        `shouldBe` Nothing

    it "makes no move once the game is won" $ do
      let won = (bidding Nothing strongHand) {previousRounds = replicate 4 ((PlayerOne, 63), Map.singleton PlayerOne 63)}
      cpuMove PlayerOne won `shouldBe` Nothing

    it "makes no move for a view which is not its own" $
      chooseMove PlayerOne (viewFor (connOf PlayerTwo) (bidding Nothing strongHand)) `shouldBe` Nothing

  describe "in whole games" $ do
    it "four CPUs only make moves the game accepts, and always finish" $
      property $ \seed -> case playGame (const cpuMover) seed of
        Left failure -> counterexample failure False
        Right (won, restarted) ->
          counterexample "no winner" (getGameOver won)
            .&&. counterexample "no new game" (null (previousRounds restarted))

    -- The seeds are fixed, so the number of wins does not vary between runs.
    it "a CPU team beats the random test player in nearly every game" $ do
      let games = [cpuTeamWins (if even seed then TeamOneThree else TeamTwoFour) seed | seed <- [1 .. 200]]
      wins <- either fail (pure . length . filter id) (foldM (\done game -> (: done) <$> game) [] games)
      wins `shouldSatisfy` (>= 190)
