-- | What a computer player does. It is given only what a person in its seat is
-- told, the `PlayerView`, so it cannot see other hands, the kitty, the discards
-- or the deal to come. The rules are fixed: no searching ahead, no counting
-- cards and no bidding double 63.
module CpuPlayer
  ( chooseMove,
  )
where

import Card
import Control.Monad (guard)
import Data.List (maximumBy, minimumBy, partition, sortOn)
import qualified Data.Map as Map
import Data.Ord (Down (..), comparing)
import GameAction
import GameState (FinishedRound (..), Summary (..), biddingComplete)
import Player
import PlayerView
import SixtyThree (compareCards, isTrump, partner, suits)

-- | The move the CPU in this seat wants to make now, or `Nothing` if it has
-- nothing to do. The view must be the one for this seat.
chooseMove :: Player -> PlayerView -> Maybe GameAction
chooseMove seat view
  | Just finished <- summaryFinishedRound summary =
    Confirm <$ guard (seat `elem` finishedStillToConfirm finished)
  | Just _ <- summaryWinner summary = Nothing
  | otherwise = Map.lookup seat (viewHands view) >>= moveInRound seat view
  where
    summary = viewSummary view

moveInRound :: Player -> PlayerView -> [Card] -> Maybe GameAction
moveInRound seat view hand
  | null hand = Nothing
  | not (biddingComplete (viewCurrentBid view) (viewBidPassed view)) =
    onTurn (chooseBid seat (viewCurrentBid view) hand)
  | otherwise = case viewTrump view of
    Nothing -> onTurn (PickTrump (bestSuit hand))
    -- Shedding does not wait for a turn.
    Just trumpSuit
      | length hand > handSize -> Just (chooseShed trumpSuit hand)
      | all (<= handSize) (Map.elems (viewHandSizes view)) ->
        onTurn (Play (chooseCard seat trumpSuit view hand))
      | otherwise -> Nothing
  where
    onTurn move = move <$ guard (viewPlayerInControl view == seat)

-- | How many cards everyone holds once play starts.
handSize :: Int
handSize = 6

-- Bidding

-- Raises by the least allowed while the hand is worth it, and never against its
-- own partner.
chooseBid :: Player -> Maybe (Player, Integer) -> [Card] -> GameAction
chooseBid seat currentBid hand
  | partnerHoldsBid || lowest > min 63 (suitValue hand (bestSuit hand)) = BidPass
  | otherwise = Bid lowest
  where
    lowest = maybe 25 ((+ 1) . snd) currentBid
    partnerHoldsBid = fmap fst currentBid == Just (partner seat)

bestSuit :: [Card] -> Suit
bestSuit hand = maximumBy (comparing (suitValue hand)) suits

-- | What the hand is likely to win with this suit as trump. Every trump counts
-- for something, and those which win or carry points count for more.
suitValue :: [Card] -> Suit -> Integer
suitValue hand trumpSuit = sum (map worth trumps)
  where
    trumps = filter (isTrump trumpSuit) hand
    hasAce = FaceCard trumpSuit Ace `elem` hand
    worth :: Card -> Integer
    worth Joker = 7
    worth (FaceCard _ Ace) = 12
    -- The king is only safe from the ace when holding the ace too, or enough
    -- other trump to play first.
    worth (FaceCard _ King) = if hasAce || length trumps > 3 then 22 else 10
    worth (FaceCard _ Queen) = 7
    worth (FaceCard _ Nine) = 7
    worth _ = 4

-- Shedding

-- | Keeps the best six cards: trump worth points, then high trump, then high
-- cards of other suits. Points which do not fit go to the partner, as they may
-- not be discarded, and everything else is discarded.
--
-- Passing only happens when holding more than six trump worth points. There are
-- nine in all, so a partner who is passed some can never have to pass them back.
chooseShed :: Suit -> [Card] -> GameAction
chooseShed trumpSuit hand
  | null extraPoints = Discard others
  | otherwise = PassCards extraPoints
  where
    excess = drop handSize (sortOn (Down . keepRank) hand)
    (extraPoints, others) = partition ((> 0) . cardScore trumpSuit) excess
    keepRank card =
      (isTrump trumpSuit card, cardScore trumpSuit card > 0, cardScore trumpSuit card, strength trumpSuit card)

-- Playing

chooseCard :: Player -> Suit -> PlayerView -> [Card] -> Card
chooseCard seat trumpSuit view hand =
  case Map.toList (viewCardsInPlay view) of
    [] -> lead trumpSuit legal
    played
      | winner == partner seat -> feed trumpSuit legal
      | otherwise -> takeOrDuck trumpSuit beats legal
      where
        (winner, winningCard) = maximumBy (\(_, a) (_, b) -> order a b) played
        beats card = order card winningCard == GT
        order = compareCards trumpSuit (viewFirstCardPlayed view >>= cardSuit)
  where
    legal = legalCards trumpSuit view hand
    cardSuit (FaceCard suit _) = Just suit
    cardSuit Joker = Nothing

-- The game's rules on what may be played: trump must be led to the first trick,
-- and followed when led, by anyone who has some.
legalCards :: Suit -> PlayerView -> [Card] -> [Card]
legalCards trumpSuit view hand
  | mustPlayTrump && not (null trumps) = trumps
  | otherwise = hand
  where
    trumps = filter (isTrump trumpSuit) hand
    isFirstLead = null (viewCardsInPlay view) && null (viewTricks view)
    trumpWasLed = maybe False (isTrump trumpSuit) (viewFirstCardPlayed view)
    mustPlayTrump = isFirstLead || trumpWasLed

-- The ace of trump cannot be beaten. Without it, give away as little as possible.
lead :: Suit -> [Card] -> Card
lead trumpSuit legal
  | ace `elem` legal = ace
  | otherwise = cheapest trumpSuit legal
  where
    ace = FaceCard trumpSuit Ace

-- The most points, or failing any, the weakest card.
feed :: Suit -> [Card] -> Card
feed trumpSuit =
  minimumBy (comparing (\card -> (Down (cardScore trumpSuit card), strength trumpSuit card)))

-- Wins with the cheapest card that will, and otherwise throws the cheapest.
takeOrDuck :: Suit -> (Card -> Bool) -> [Card] -> Card
takeOrDuck trumpSuit beats legal =
  cheapest trumpSuit (if null winners then legal else winners)
  where
    winners = filter beats legal

-- The fewest points, then the weakest. The list must not be empty.
cheapest :: Suit -> [Card] -> Card
cheapest trumpSuit =
  minimumBy (comparing (\card -> (cardScore trumpSuit card, strength trumpSuit card)))

-- | Orders cards by what they can beat, leaving aside the suit led: any trump
-- over any other card, and among trump the joker lowest, then the off five.
strength :: Suit -> Card -> (Bool, Bool, Bool, Maybe Face)
strength trumpSuit card = case card of
  Joker -> (True, False, False, Nothing)
  FaceCard suit face -> (isTrump trumpSuit card, True, suit == trumpSuit, Just face)
