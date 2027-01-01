{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module SixtyThree where

import Card
import Confirmations
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set
import GameAction
import GameState
import Import
import Player
import Shuffle
import System.Random
import Util
import Prelude (enumFrom, foldl, head, succ, toEnum)

generateEnumValues :: (Enum a) => [a]
generateEnumValues = enumFrom (toEnum 0)

suits :: [Suit]
suits = generateEnumValues

faces :: [Face]
faces = generateEnumValues

deck :: [Card]
deck =
  Joker : [FaceCard suit face | suit <- suits, face <- faces]

deal :: RandomGen g => [Card] -> g -> (([Card], [Card], [Card], [Card], [Card]), g)
deal unshuffled gen =
  if all hasAceOrFace [hand1, hand2, hand3, hand4]
    then (dealt, gen')
    else deal cards gen'
  where
    (cards, gen') = shuffle unshuffled gen
    hand1 = take 12 cards
    hand2 = take 12 $ drop 12 cards
    hand3 = take 12 $ drop 24 cards
    hand4 = take 12 $ drop 36 cards
    kitty_ = drop 48 cards
    dealt = (hand1, hand2, hand3, hand4, kitty_)

hasAceOrFace :: [Card] -> Bool
hasAceOrFace cards = not $ null acesAndFaces
  where
    acesAndFaces = filter isAceOrFace cards
    isAceOrFace :: Card -> Bool
    isAceOrFace (FaceCard _ Ace) = True
    isAceOrFace (FaceCard _ King) = True
    isAceOrFace (FaceCard _ Queen) = True
    isAceOrFace (FaceCard _ Jack) = True
    isAceOrFace _ = False

isTrumpMaybe :: Maybe Suit -> Card -> Bool
isTrumpMaybe Nothing c = False
isTrumpMaybe (Just t) c = isTrump t c

isTrump :: Suit -> Card -> Bool
isTrump t (FaceCard suit Five) = suit == t || suit == oppositeTrump t
isTrump t (FaceCard suit _) = suit == t
isTrump _ Joker = True

cardSuit :: Card -> Maybe Suit
cardSuit (FaceCard suit _) = Just suit
cardSuit Joker = Nothing

-- The suit led only decides between two cards that are not trump, where it
-- acts as trump: it beats every other suit whatever the faces.
compareCards :: Suit -> Maybe Suit -> Card -> Card -> Ordering
compareCards trumpSuit ledSuit a b =
  case (a, b) of
    (FaceCard asuit aface, FaceCard bsuit bface) ->
      case (isTrump trumpSuit a, isTrump trumpSuit b) of
        (True, True) -> case (asuit == trumpSuit, bsuit == trumpSuit) of
          (True, False) -> GT
          (False, True) -> LT
          _ -> compare aface bface
        (True, False) -> GT
        (False, True) -> LT
        (False, False) -> compare (followsLed asuit, aface) (followsLed bsuit, bface)
    (Joker, _) -> if isTrump trumpSuit b then LT else GT
    (_, Joker) -> if isTrump trumpSuit a then GT else LT
  where
    followsLed suit = Just suit == ledSuit

-- The led card may be omitted when only the points matter: it can change the
-- winner of a trick with no trump only, and such a trick is worth nothing.
scoreTrick :: Suit -> Maybe Card -> Map Player Card -> (Player, Integer)
scoreTrick trumpSuit ledCard trick = (winner, totalScore)
  where
    scores = Map.toList $ Map.map (cardScore trumpSuit) trick
    totalScore = foldl (+) 0 (map snd scores)
    ledSuit = ledCard >>= cardSuit
    sortedCards = List.sortBy (\(_, a) (_, b) -> compareCards trumpSuit ledSuit b a) (Map.toList trick)
    winner = fst . head $ sortedCards

-- Stored tricks do not record who led. That is fine here, because any trick
-- worth points has a trump in it and is won regardless of the suit led.
scoreTricks :: Suit -> [Map Player Card] -> Map Player Integer
scoreTricks trumpSuit ts = foldl foldScores Map.empty scores
  where
    scores :: [(Player, Integer)]
    scores = List.map (scoreTrick trumpSuit Nothing) ts
    foldScores :: Map Player Integer -> (Player, Integer) -> Map Player Integer
    foldScores acc (winner, score) =
      Map.insert winner (score + Map.findWithDefault 0 winner acc) acc

players :: [Player]
players = generateEnumValues

enumNext :: (Eq a, Bounded a, Enum a) => a -> a
enumNext a = if maxBound == a then minBound else succ a

partner :: Player -> Player
partner p =
  case p of
    PlayerOne -> PlayerThree
    PlayerTwo -> PlayerFour
    PlayerThree -> PlayerOne
    PlayerFour -> PlayerTwo

hasPassed :: Map Player Bool -> Player -> Bool
hasPassed passed player = Map.findWithDefault False player passed

-- Passing is final for the round, so the auction's turn skips anyone who has
-- passed. Bidding ends at three passes, so someone is always left to find;
-- the fallback only keeps this total.
nextBidder :: Map Player Bool -> Player -> Player
nextBidder passed player =
  fromMaybe player $ List.find (not . hasPassed passed) clockwise
  where
    clockwise = take (length players) $ drop 1 $ List.iterate enumNext player

-- Scores the round once the last card has been played. Its cards stay where they
-- are, for everyone to see, until `startNextRound`.
maybeFinishRound :: GameState -> GameState
maybeFinishRound state =
  if null allHands
    then case (currentBid state, trump state) of
      (Just bid, Just t) ->
        state
          { previousRounds = (bid, scoreTricks t (tricks state)) : previousRounds state,
            roundOver = Just noConfirmations
          }
      -- TODO this should really be an error or something
      _ -> state
    else state
  where
    allHands = concatMap (`getHand` state) players

-- Clears away the finished round and deals the next one, keeping the scores.
startNextRound :: GameState -> GameState
startNextRound state =
  dealRound
    initialGameState
      { previousRounds = previousRounds state,
        dealer = nextDealer,
        playerInControl = enumNext nextDealer,
        playersByConnId = playersByConnId state,
        g = g state
      }
  where
    nextDealer = enumNext (dealer state)

-- A new game in the same seats: nothing carries over but who sits where, and the
-- deal, which keeps passing to the left.
startNextGame :: GameState -> GameState
startNextGame state = startNextRound state {previousRounds = []}

-- The only move between rounds, and between games. The last player to confirm
-- brings the next hand, of a new game if this one has been won.
reduceRoundOver :: Confirmations -> GameState -> (Player, GameAction) -> Either String GameState
reduceRoundOver confirmations state (player, Confirm) =
  Right $
    maybe
      (next state)
      (\waiting -> state {roundOver = Just waiting})
      (confirm player confirmations)
  where
    next = if getGameOver state then startNextGame else startNextRound
reduceRoundOver _ _ _ = Left "Waiting for everyone to confirm."

initializer :: StdGen -> [String] -> Either String GameState
initializer gen connIds
  | length connIds < 4 = Left "Need at least four people to start a game!"
  | (Set.toList . Set.fromList) connIds /= List.sort connIds = Left ("Connection IDs must be unique! Got: " ++ show connIds)
  | otherwise = Right $ reducer (initialGameState { g = gen, playersByConnId = Map.fromList (zip connIds players)}) (dealer initialGameState, Deal)

reducer :: GameState -> (Player, GameAction) -> GameState
reducer state action = case reducerSafe state action of
  Left err -> state -- TODO: later maybe throw: error err
  Right newState -> newState

-- | Hands a player's seat to another connection.
renamePlayer :: String -> String -> GameState -> GameState
renamePlayer old new state =
  state {playersByConnId = Map.mapKeys renamed (playersByConnId state)}
  where
    renamed connId = if connId == old then new else connId

reducerSafeConns :: GameState -> String -> GameAction -> Either String GameState
reducerSafeConns state connId action =
  case getPlayer state connId of
    Just player -> reducerSafe state (player, action)
    Nothing -> Left "You are not a player in the game!"

-- A round is under way while anyone holds cards. Before the first deal
-- (initializer) and after the last trick (maybeFinishRound) all hands are
-- empty. "Anyone" matters: a single player can run out by passing cards.
isRoundUnderWay :: GameState -> Bool
isRoundUnderWay = not . all null . Map.elems . hands

-- Shedding cards, by discarding or passing, is over once the round's first card
-- is played.
isFirstCardPlayed :: GameState -> Bool
isFirstCardPlayed state = not (null (cardsInPlay state) && null (tricks state))

dealRound :: GameState -> GameState
dealRound state =
  let ((hand1, hand2, hand3, hand4, kitty'), g') = deal deck (g state)
   in state
        { hands = Map.fromList [(PlayerOne, hand1), (PlayerTwo, hand2), (PlayerThree, hand3), (PlayerFour, hand4)],
          kitty = kitty',
          g = g'
        }

reducerSafe :: GameState -> (Player, GameAction) -> Either String GameState
reducerSafe state (player, action)
  | Just confirmations <- roundOver state = reduceRoundOver confirmations state (player, action)
  | getGameOver state = Right state
  -- A late or repeated confirmation, after the next hand is out.
  | action == Confirm = Right state
  | dealer state == player && action == Deal =
    if isRoundUnderWay state
      then Left "Cards have already been dealt this round."
      else Right (dealRound state)
  | isDiscardOrPassCards action = case action of
    PassCards cards ->
      case trump state of
        Just t ->
          let partner' = partner player
              playerHand = getHand player state
              passed = Set.fromList cards
              newHand = getHand partner' state ++ cards
              newPlayerHand = Set.toList $ Set.difference (Set.fromList playerHand) passed
              newHands = Map.insert player newPlayerHand $ Map.insert partner' newHand (hands state)
              playerHasAce = FaceCard t Ace `elem` playerHand
              passingTheJoker = Set.member Joker passed
              -- Passing only sheds excess trump: the sender keeps six.
              excessTrump = length (filter (isTrump t) playerHand) - 6
              -- The cards are appended to the partner's hand, so anything not
              -- held, or listed twice, would add a second copy to the game.
              result
                | not (all (`elem` playerHand) cards) = Left "You can only pass cards in your hand."
                | Set.size passed /= length cards = Left "You cannot pass the same card more than once."
                | not playerHasAce && passingTheJoker = Left "You cannot pass the joker if you do not have the ace."
                | isFirstCardPlayed state = Left "You cannot pass cards after the first card has been played."
                | excessTrump <= 0 = Left "You can only pass cards if you hold more than six trump."
                | not (all (isTrump t) cards) = Left "You can only pass trump."
                | length cards > excessTrump = Left "You must keep at least six trump."
                | otherwise = Right state {hands = newHands}
           in result
        Nothing -> Left "You cannot pass cards until trump has been selected."
    Discard cards ->
      case trump state of
        Nothing -> Left "cannot discard if trump not selected!"
        Just _ | isFirstCardPlayed state -> Left "You cannot discard cards after the first card has been played."
        Just t ->
          let playerHand = getHand player state
              -- Unheld and repeated cards are ignored rather than rejected, so
              -- the rules below only see what actually leaves the hand.
              removed = List.nub (filter (`elem` playerHand) cards)
              newHand = Set.toList $ Set.difference (Set.fromList playerHand) (Set.fromList removed)
           in if foldl (+) 0 (map (cardScore t) removed) > 0
                then Left "cannot discard trump worth points!"
                else
                  if length newHand >= 6
                    then
                      Right
                        state
                          { hands = Map.insert player newHand (hands state),
                            discarded = discarded state ++ removed
                          }
                    else Left "You must keep at least six cards in your hand."
  | playerInControl state == player = case action of
    -- The auction is closed once won: a later bid would hand the turn on, and a
    -- fourth pass would make getBiddingComplete false again.
    Bid _ | getBiddingComplete state -> biddingIsOver
    BidPass | getBiddingComplete state -> biddingIsOver
    Bid _ | hasPassed (bidPassed state) player -> Left "You have already passed this round."
    Bid amount ->
      if amount /= 126 && (amount > 63 || amount < 25)
        then Left "Bid must be between 25 and 63, or double 63 (126)."
        else case currentBid state of
          Just (_, highest)
            | amount <= highest -> Left $ "You cannot bid less than the current bid of " ++ show highest
          _ ->
            -- A double 63 ends the bidding, so its bidder stays in control,
            -- whether or not anyone bid before them.
            let nextInControl = if amount == 126 then player else nextBidder (bidPassed state) player
             in Right state {currentBid = Just (player, amount), playerInControl = nextInControl}
    BidPass ->
      let newBidPassed = Map.insert player True (bidPassed state)
          newState = if currentBid state == Nothing && 3 == length (filter id $ Map.elems newBidPassed)
            then state {currentBid = Just (dealer state, 25), bidPassed = newBidPassed}
            else state {bidPassed = newBidPassed}
          winner = maybe player id $ fst <$> currentBid newState
      in Right newState { playerInControl = if getBiddingComplete newState then winner else nextBidder newBidPassed player}
    Play card ->
      let
        hand = Map.findWithDefault [] player (hands state)
        playerHasTrump = (not . null) (filter (isTrumpMaybe (trump state)) hand)
        leadTrump = maybe False (isTrumpMaybe (trump state)) (firstCardPlayed state)
      in
      if getAllPlayersDiscarded state && trump state /= Nothing && any (card ==) hand
        then
          if null (cardsInPlay state) && null (tricks state) && not (isTrumpMaybe (trump state) card) && playerHasTrump
            then Left "You must lead with trump on the first round."
            else if leadTrump && playerHasTrump && (not (isTrumpMaybe (trump state) card)) && ((isTrumpMaybe (trump state)) <$> (firstCardPlayed state)) == Just True
            then Left "You cannot play off trump if trump was lead."
            else
              let newHand = filter (card /=) $ hand
                  newCardsInPlay = Map.insert player card (cardsInPlay state)
                  roundIsOver = Map.size newCardsInPlay == 4
                  -- todo unsafe but what is better
                  trumpSuit = head $ maybeToList $ trump state
                  -- the first card of a trick is the one being led
                  ledCard = fromMaybe card (firstCardPlayed state)
                  (trickWinner, _) = scoreTrick trumpSuit (Just ledCard) newCardsInPlay
              in Right $
                    maybeFinishRound $
                      state
                        { hands = Map.insert player newHand (hands state),
                          firstCardPlayed = if roundIsOver
                                               then Nothing
                                               else case firstCardPlayed state of
                                                      Nothing -> Just card
                                                      a -> a,
                          cardsInPlay =
                            if roundIsOver
                              then Map.empty
                              else newCardsInPlay,
                          tricks =
                            if roundIsOver
                              then newCardsInPlay : tricks state
                              else tricks state,
                          playerInControl = if roundIsOver
                                               then trickWinner
                                               else enumNext player
                        }
            else if trump state == Nothing
              then Left "You cannot play a card until trump is selected."
              else if not (getAllPlayersDiscarded state)
                then Left "You cannot play a card until everyone has discarded."
                else if not (any (card ==) (Map.findWithDefault [] player (hands state)))
                  then Left "You cannot play a card that is not in your hand."
                  else Left "You cannot play a card right now!"
    PickTrump suit
      | not (getBiddingComplete state) -> Left "Bidding is not over yet."
      | isJust (trump state) -> Left "Trump has already been selected."
      | otherwise ->
        let newHand = kitty state ++ Map.findWithDefault [] player (hands state)
         in Right
              state
                { trump = Just suit,
                  kitty = [],
                  hands = Map.insert player newHand (hands state),
                  playerInControl = player
                }
    _ -> Right state
  | playerInControl state /= player = Left "It is not your turn!"
  | otherwise = Right state
  where
    biddingIsOver = Left "Bidding is over."
