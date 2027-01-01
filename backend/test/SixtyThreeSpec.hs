{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module SixtyThreeSpec
  ( spec,
    -- the random test player, also used as the CPU player's opponent
    chooseBid,
    chooseTrump,
    shedOptions,
    legalPlays,
  )
where

import Card
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import GameAction
import GameState
import Import
import Player
import Shuffle
import SixtyThree
import System.Random
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Prelude (foldl, head, print, putStrLn)

playGame :: [(Player, GameAction)] -> GameState
playGame = foldl reducer initialGameState

playGameFrom :: GameState -> [(Player, GameAction)] -> GameState
playGameFrom = foldl reducer

prop_ace_or_face i =
  withMaxSuccess 1000 $
    all hasAceOrFace [hand1, hand2, hand3, hand4] `shouldBe` True
  where
    (hand1, hand2, hand3, hand4, kitty) = fst $ deal deck (mkStdGen i)

prop_is_trump :: Suit -> Card -> Property
prop_is_trump trumpSuit card =
  classify (card == Joker) "joker" $
    classify
      ( case card of
          FaceCard suit _ -> suit == trumpSuit
          _ -> False
      )
      "in suit"
      $ classify
        ( case card of
            FaceCard suit Five -> suit == oppositeTrump trumpSuit
            _ -> False
        )
        "opposite five"
        $ classify
          ( case card of
              FaceCard suit _ -> suit /= trumpSuit
              _ -> False
          )
          "out of suit"
          $ isTrump trumpSuit card
            === case card of
              Joker -> True
              FaceCard suit face -> suit == trumpSuit || (suit == oppositeTrump trumpSuit && face == Five)

instance Arbitrary Suit where
  arbitrary = elements suits

instance Arbitrary Face where
  arbitrary = elements faces

instance Arbitrary Card where
  arbitrary = frequency [(1, return Joker), (51, FaceCard <$> arbitrary <*> arbitrary)]

instance Arbitrary Player where
  arbitrary = elements players

instance Arbitrary GameAction where
  arbitrary =
    oneof
      [ return Deal,
        return BidPass,
        Bid <$> arbitrary,
        Play <$> arbitrary,
        PickTrump <$> arbitrary,
        -- TODO: state prop here, can't discard cards you don't have!
        GameAction.Discard <$> arbitrary,
        -- TODO: state prop here, can't pass cards you don't have!
        PassCards <$> arbitrary,
        return Confirm
      ]

gameOverState :: GameState
gameOverState = initialGameState {previousRounds = rounds}
  where
    rounds = [round, round]
    round :: Round
    round = ((PlayerOne, 25), Map.fromList [(PlayerOne, 126)])

classifyAction :: GameAction -> String
classifyAction a =
  case a of
    Deal -> "Deal"
    BidPass -> "BidPass"
    Bid _ -> "Bid"
    Play _ -> "Play"
    PickTrump _ -> "PickTrump"
    GameAction.Discard _ -> "Discard"
    PassCards _ -> "PassCards"
    Confirm -> "Confirm"

prop_game_over :: Player -> GameAction -> Property
prop_game_over player action =
  classify True (classifyAction action) $
    reducer gameOverState (player, action) === gameOverState

spec :: Spec
spec = do
  describe "initializer" $ do
    let connIds = ["abcd", "efgh", "ijkl", "mnop"]
    let expectedPlayerMap =
          Map.fromList [ ("abcd", PlayerOne)
                       , ("efgh", PlayerTwo)
                       , ("ijkl", PlayerThree)
                       , ("mnop", PlayerFour)
                       ]
    let g = mkStdGen 0

    it "should fail if less than four conns" $ do
      initializer g (take 3 connIds) `shouldBe` Left "Need at least four people to start a game!"

    it "should map players if four conns" $ do
      playersByConnId <$> initializer g (reverse connIds) `shouldBe` Right (Map.fromList (zip (reverse connIds) players))

    it "should map first four players if more than four conns" $ do
      playersByConnId <$> initializer g (connIds ++ ["qrst"]) `shouldBe` Right expectedPlayerMap

    it "should ensure connIds are unique" $ do
      initializer g ["wxyz", "qrst", "wxyz", "ijkl"]
        `shouldBe` Left "Connection IDs must be unique! Got: [\"wxyz\",\"qrst\",\"wxyz\",\"ijkl\"]"

  describe "partner" $ do
    it "should always be your partners' partner" $
      property $
        \player -> partner (partner player) === player

  describe "isTrump" $ do
    it "returns true if card is trump" $ property prop_is_trump

  describe "compareCards" $ do
    it "orders them by trump then face rank" $ do
      let a = FaceCard Hearts Ace
      let b = FaceCard Hearts Five
      let c = FaceCard Diamonds Five
      let d = FaceCard Spades Jack

      compareCards Hearts Nothing a b `shouldBe` GT
      compareCards Hearts Nothing a c `shouldBe` GT
      compareCards Hearts Nothing a d `shouldBe` GT
      compareCards Hearts Nothing b a `shouldBe` LT
      compareCards Hearts Nothing b c `shouldBe` GT
      compareCards Hearts Nothing b d `shouldBe` GT
      compareCards Hearts Nothing c a `shouldBe` LT
      compareCards Hearts Nothing c b `shouldBe` LT
      compareCards Hearts Nothing c d `shouldBe` GT
      compareCards Hearts Nothing d a `shouldBe` LT
      compareCards Hearts Nothing d b `shouldBe` LT
      compareCards Hearts Nothing d c `shouldBe` LT

      compareCards Hearts Nothing Joker d `shouldBe` GT
      compareCards Hearts Nothing Joker (FaceCard Hearts Two) `shouldBe` LT
      compareCards Hearts Nothing (FaceCard Hearts Two) Joker `shouldBe` GT

    it "ranks the suit led above other suits that are not trump" $ do
      let ledTwo = FaceCard Clubs Two
      let offKing = FaceCard Diamonds King
      let compareLed = compareCards Hearts (Just Clubs)

      compareLed ledTwo offKing `shouldBe` GT
      compareLed offKing ledTwo `shouldBe` LT
      compareLed (FaceCard Clubs Nine) ledTwo `shouldBe` GT

    it "ranks any trump above the suit led" $ do
      let ledAce = FaceCard Clubs Ace
      let compareLed = compareCards Hearts (Just Clubs)

      compareLed (FaceCard Hearts Two) ledAce `shouldBe` GT
      compareLed (FaceCard Diamonds Five) ledAce `shouldBe` GT
      compareLed Joker ledAce `shouldBe` GT

  describe "scoreTrick" $ do
    it "returns the winning player and the total points" $ do
      let trick = Map.fromList [(PlayerFour, FaceCard Hearts King), (PlayerOne, FaceCard Hearts Two), (PlayerTwo, FaceCard Hearts Ten), (PlayerThree, FaceCard Hearts Jack)]
      scoreTrick Hearts Nothing trick `shouldBe` (PlayerFour, 28)
      let trick' =
            Map.fromList
              [ (PlayerFour, FaceCard Hearts Ace),
                (PlayerOne, FaceCard Hearts Five),
                (PlayerTwo, FaceCard Diamonds Five),
                (PlayerThree, FaceCard Spades Jack)
              ]
      scoreTrick Hearts Nothing trick' `shouldBe` (PlayerFour, 11)

    it "gives a trick with no trump no points, so who led it cannot affect them" $
      property $ \trumpSuit first second third fourth ->
        let cards = [first, second, third, fourth]
         in not (any (isTrump trumpSuit) cards) ==>
              sum (map (cardScore trumpSuit) cards) === 0

  describe "scoreTricks" $ do
    it "returns a map of player to score for all the tricks" $ do
      let tricks =
            [ Map.fromList [(PlayerFour, FaceCard Hearts King), (PlayerOne, FaceCard Hearts Two), (PlayerTwo, FaceCard Hearts Ten), (PlayerThree, FaceCard Hearts Jack)],
              Map.fromList [(PlayerFour, FaceCard Hearts Ace), (PlayerOne, FaceCard Hearts Five), (PlayerTwo, FaceCard Diamonds Five), (PlayerThree, FaceCard Spades Jack)]
            ]
      scoreTricks Hearts tricks `shouldBe` Map.fromList [(PlayerFour, 39)]

  describe "card points" $ do
    it "scores cards according to trump" $ do
      cardScore Hearts (FaceCard Hearts Ace) `shouldBe` 1
      cardScore Hearts (FaceCard Hearts King) `shouldBe` 25
      cardScore Hearts (FaceCard Hearts Jack) `shouldBe` 1
      cardScore Hearts (FaceCard Hearts Ten) `shouldBe` 1
      cardScore Hearts (FaceCard Hearts Nine) `shouldBe` 9
      cardScore Hearts (FaceCard Hearts Five) `shouldBe` 5
      cardScore Hearts (FaceCard Diamonds Five) `shouldBe` 5
      cardScore Hearts (FaceCard Hearts Two) `shouldBe` 1
      cardScore Hearts Joker `shouldBe` 15

  describe "deal" $ do
    it "returns four hands, kitty, and rest" $ do
      let (hand1, hand2, hand3, hand4, kitty) = fst $ deal deck (mkStdGen 1)
      length hand1 `shouldBe` 12
      length hand2 `shouldBe` 12
      length hand3 `shouldBe` 12
      length hand4 `shouldBe` 12
      length kitty `shouldBe` 5

    it "deal action deals cards" $ do
      let state = playGame [(dealer initialGameState, Deal)]
      getBiddingComplete state `shouldBe` False
      length (getHand PlayerOne state) `shouldBe` 12
      length (getHand PlayerTwo state) `shouldBe` 12
      length (getHand PlayerThree state) `shouldBe` 12
      length (getHand PlayerFour state) `shouldBe` 12
      length (getKitty state) `shouldBe` 5

    it "always deals hands with ace or face" $ property prop_ace_or_face

    it "can optionally deal with misdeals, and dealer loses turn" $ do
      pending

  describe "initial state" $ do
    it "no bids" $ do
      getBid initialGameState `shouldBe` Nothing
    it "starts with PlayerOne" $ do
      getCurrentPlayer initialGameState `shouldBe` PlayerOne
    it "starts bidding" $ do
      getBiddingComplete initialGameState `shouldBe` False

  describe "dealing" $ do
    let redeal state = reducerSafe state (dealer state, Deal)
    let alreadyDealt = Left "Cards have already been dealt this round."
    let dealt = playGame [(dealer initialGameState, Deal)]
    let trumpPicked = playGameFrom dealt [(PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]

    it "cannot redeal if game in progress!" $ do
      let underWay =
            [ dealt,
              reducer dealt (PlayerOne, Bid 25),
              trumpPicked,
              playAllDiscards trumpPicked,
              playTrickRound (playAllDiscards trumpPicked)
            ]
      mapM_ (\state -> redeal state `shouldBe` alreadyDealt) underWay

    it "cannot redeal when one player has run out of cards" $ do
      let state = trumpPicked {hands = Map.delete PlayerOne (hands trumpPicked)}
      redeal state `shouldBe` alreadyDealt

    it "deals the first round when the game is initialized" $ do
      let state = initializer (mkStdGen 0) ["abcd", "efgh", "ijkl", "mnop"]
      map length . Map.elems . hands <$> state `shouldBe` Right [12, 12, 12, 12]
      (state >>= redeal) `shouldBe` alreadyDealt

    it "deals the next round when a round finishes" $ do
      let state = confirmAll (playAllTricks (playAllDiscards trumpPicked))
      length (previousRounds state) `shouldBe` 1
      map length (Map.elems (hands state)) `shouldBe` [12, 12, 12, 12]
      redeal state `shouldBe` alreadyDealt

  describe "bidding" $ do
    it "can configure a minimum bid" $ do
      pending

    it "can set bid" $ do
      let bid1 = reducer initialGameState (PlayerOne, Bid 25)
      getBid bid1 `shouldBe` Just (PlayerOne, 25)
      getCurrentPlayer bid1 `shouldBe` PlayerTwo

      let bid2 = reducer bid1 (PlayerTwo, Bid 26)
      getBid bid2 `shouldBe` Just (PlayerTwo, 26)
      getCurrentPlayer bid2 `shouldBe` PlayerThree

      let bid3 = reducer bid2 (PlayerThree, Bid 27)
      getBid bid3 `shouldBe` Just (PlayerThree, 27)
      getCurrentPlayer bid3 `shouldBe` PlayerFour

      let bid4 = reducer bid3 (PlayerFour, Bid 28)
      getBid bid4 `shouldBe` Just (PlayerFour, 28)
      getCurrentPlayer bid4 `shouldBe` PlayerOne

    it "can't set bid if not your turn" $ do
      getBid (reducer initialGameState (PlayerTwo, Bid 25)) `shouldBe` getBid initialGameState

    it "can't bid less than max bid" $ do
      let bid1 = reducer initialGameState (PlayerOne, Bid 40)
      getBid bid1 `shouldBe` Just (PlayerOne, 40)
      getCurrentPlayer bid1 `shouldBe` PlayerTwo

      let bid2 = reducer bid1 (PlayerTwo, Bid 39)
      bid2 `shouldBe` bid1

    it "can't bid less than 25" $ do
      reducer initialGameState (PlayerOne, Bid 24) `shouldBe` initialGameState

    it "can't bid > 63 except for 126" $ do
      reducer initialGameState (PlayerOne, Bid 64) `shouldBe` initialGameState
      reducer initialGameState (PlayerOne, Bid 125) `shouldBe` initialGameState
      reducer initialGameState (PlayerOne, Bid 127) `shouldBe` initialGameState
      let double = reducer initialGameState (PlayerOne, Bid 126)
      getBid double `shouldBe` Just (PlayerOne, 126)

    it "bid is won when three players pass" $ do
      let actions = [(PlayerOne, BidPass), (PlayerTwo, Bid 30), (PlayerThree, BidPass), (PlayerFour, BidPass)]
      let state = foldl reducer initialGameState actions
      getBid state `shouldBe` Just (PlayerTwo, 30)
      getBiddingComplete state `shouldBe` True
      getCurrentPlayer state `shouldBe` PlayerTwo

    it "bid is defaulted to the dealer at 25 if the others pass and no bid" $ do
      let actions = [(PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass)]
      let state = foldl reducer initialGameState actions
      getDealer state `shouldBe` PlayerFour
      getBid state `shouldBe` Just (PlayerFour, 25)
      getCurrentPlayer state `shouldBe` PlayerFour

    it "bid is won when double 63 is bid" $ do
      let actions = [(PlayerOne, Bid 25), (PlayerTwo, Bid 126)]
      let state = foldl reducer initialGameState actions
      getBid state `shouldBe` Just (PlayerTwo, 126)
      getBiddingComplete state `shouldBe` True
      getCurrentPlayer state `shouldBe` PlayerTwo

    it "cannot pick trump if you did not win the bid" $ do
      let actions = [(PlayerOne, Bid 25), (PlayerTwo, Bid 126)]
      let state = foldl reducer initialGameState actions
      getBid state `shouldBe` Just (PlayerTwo, 126)
      getBiddingComplete state `shouldBe` True
      getCurrentPlayer state `shouldBe` PlayerTwo

      reducerSafe state (PlayerThree, PickTrump Spades) `shouldBe` Left "It is not your turn!"

    it "cannot pick trump before anyone has bid" $ do
      let state = playGame [(dealer initialGameState, Deal)]

      reducerSafe state (PlayerOne, PickTrump Spades) `shouldBe` Left "Bidding is not over yet."

    it "cannot pick trump while bidding is still open" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, Bid 25), (PlayerTwo, BidPass), (PlayerThree, BidPass)]
      let state = playGame actions
      getCurrentPlayer state `shouldBe` PlayerFour

      reducerSafe state (PlayerFour, PickTrump Spades) `shouldBe` Left "Bidding is not over yet."

    it "can pick trump after winning with double 63" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, Bid 25), (PlayerTwo, Bid 126)]
      let state = playGame actions

      getTrump <$> reducerSafe state (PlayerTwo, PickTrump Spades) `shouldBe` Right (Just Spades)

    it "keeps control with the bidder after an opening double 63" $ do
      let dealt = playGame [(dealer initialGameState, Deal)]
      let afterBid = reducerSafe dealt (PlayerOne, Bid 126)

      getCurrentPlayer <$> afterBid `shouldBe` Right PlayerOne
      (getTrump <$> (afterBid >>= \s -> reducerSafe s (PlayerOne, PickTrump Spades))) `shouldBe` Right (Just Spades)
      (afterBid >>= \s -> reducerSafe s (PlayerTwo, PickTrump Spades)) `shouldBe` Left "It is not your turn!"

    it "cannot pick trump a second time" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let state = playGame actions
      getTrump state `shouldBe` Just Hearts

      reducerSafe state (PlayerFour, PickTrump Spades) `shouldBe` Left "Trump has already been selected."
      reducerSafe state (PlayerFour, PickTrump Hearts) `shouldBe` Left "Trump has already been selected."

    describe "after passing" $ do
      let alreadyPassed = Left "You have already passed this round."
      let play state actions = foldl (\s action -> s >>= (`reducerSafe` action)) (Right state) actions
      let dealt = playGame [(dealer initialGameState, Deal)]

      it "skips passed players for the rest of the auction" $ do
        let opening = [(PlayerOne, Bid 25), (PlayerTwo, BidPass), (PlayerThree, Bid 30), (PlayerFour, Bid 31), (PlayerOne, Bid 32)]
        getCurrentPlayer <$> play dealt opening `shouldBe` Right PlayerThree

        let secondTime = opening ++ [(PlayerThree, BidPass)]
        getCurrentPlayer <$> play dealt secondTime `shouldBe` Right PlayerFour
        getCurrentPlayer <$> play dealt (secondTime ++ [(PlayerFour, Bid 33)]) `shouldBe` Right PlayerOne

        let finished = play dealt (secondTime ++ [(PlayerFour, Bid 33), (PlayerOne, BidPass)])
        getBiddingComplete <$> finished `shouldBe` Right True
        getBid <$> finished `shouldBe` Right (Just (PlayerFour, 33))
        getCurrentPlayer <$> finished `shouldBe` Right PlayerFour

      it "skips players who passed before the first bid" $ do
        let actions = [(PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, Bid 30), (PlayerFour, Bid 31)]
        getCurrentPlayer <$> play dealt actions `shouldBe` Right PlayerThree

      it "does not let a passed player act out of turn" $ do
        let actions = [(PlayerOne, Bid 25), (PlayerTwo, BidPass), (PlayerThree, Bid 30), (PlayerFour, Bid 31), (PlayerOne, Bid 32)]
        play dealt (actions ++ [(PlayerTwo, Bid 40)]) `shouldBe` Left "It is not your turn!"

      it "rejects a bid from a passed player even if they hold the turn" $ do
        let passed = play dealt [(PlayerOne, Bid 25), (PlayerTwo, BidPass)]
        let forced = (\s -> s {playerInControl = PlayerTwo}) <$> passed
        mapM_
          (\amount -> (forced >>= (`reducerSafe` (PlayerTwo, Bid amount))) `shouldBe` alreadyPassed)
          [30, 126]

      -- True passes, False raises by one (passing once the bid cannot be raised)
      prop "always hands the turn to someone who can still bid, until bidding ends" $ \choices ->
        let act state passes =
              let player = getCurrentPlayer state
                  amount = maybe 25 ((+ 1) . snd) (getBid state)
                  action = if passes || amount > 63 then BidPass else Bid amount
               in reducerSafe state (player, action)
            step result passes =
              result >>= \state ->
                if getBiddingComplete state then Right state else act state passes
            canStillBid state =
              getBiddingComplete state
                || not (Map.findWithDefault False (getCurrentPlayer state) (bidPassed state))
            states = List.scanl' step (Right dealt) (choices ++ replicate 4 True)
         in all (either (const False) canStillBid) states
              && either (const False) getBiddingComplete (List.last states)

    describe "once bidding is over" $ do
      let biddingOver = Left "Bidding is over."
      let afterDeal actions = playGame ((dealer initialGameState, Deal) : actions)
      -- every way the auction can end, with the player left in control
      let finished =
            [ ( "three passes after a bid",
                afterDeal [(PlayerOne, Bid 30), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, BidPass)],
                PlayerOne
              ),
              ( "the dealer default",
                afterDeal [(PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass)],
                PlayerFour
              ),
              ("an opening double 63", afterDeal [(PlayerOne, Bid 126)], PlayerOne),
              ("a double 63 over a bid", afterDeal [(PlayerOne, Bid 25), (PlayerTwo, Bid 126)], PlayerTwo)
            ]
      let rejects state player =
            mapM_
              (\action -> reducerSafe state (player, action) `shouldBe` biddingOver)
              [Bid 63, Bid 126, BidPass]

      mapM_
        ( \(name, state, winner) -> it ("rejects bids and passes after " ++ name) $ do
            getBiddingComplete state `shouldBe` True
            getCurrentPlayer state `shouldBe` winner
            rejects state winner
            getTrump <$> reducerSafe state (winner, PickTrump Spades) `shouldBe` Right (Just Spades)
        )
        finished

      it "rejects bids and passes while discarding and during tricks" $ do
        let trumpPicked = afterDeal [(PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
        let tricking = playTurn (playAllDiscards trumpPicked)
        mapM_ (\state -> rejects state (getCurrentPlayer state)) [trumpPicked, tricking]

      it "opens bidding again in the next round" $ do
        let trumpPicked = afterDeal [(PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
        let nextRound = confirmAll (playAllTricks (playAllDiscards trumpPicked))
        let opener = getCurrentPlayer nextRound
        getBid <$> reducerSafe nextRound (opener, Bid 25) `shouldBe` Right (Just (opener, 25))
        reducerSafe nextRound (opener, BidPass) `shouldSatisfy` either (const False) (const True)

  describe "between rounds" $ do
    let trumpPicked = playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
    let finished = playAllTricks (playAllDiscards trumpPicked)
    let confirmBy = foldl (\state player -> reducer state (player, Confirm))
    let stillToConfirm = fmap finishedStillToConfirm . summaryFinishedRound . summarize
    let handsOf state = map (length . (`getHand` state)) players

    it "keeps the finished round on show after the last card" $ do
      handsOf finished `shouldBe` [0, 0, 0, 0]
      length (getTricks finished) `shouldBe` 6
      getTrump finished `shouldBe` Just Hearts
      getBid finished `shouldBe` getBid trumpPicked
      dealer finished `shouldBe` dealer trumpPicked
      length (previousRounds finished) `shouldBe` 1
      summaryTrick (summarize finished) `shouldSatisfy` Maybe.isJust
      summaryFinishedRound (summarize finished)
        `shouldBe` fmap (\scored -> FinishedRound (calcRoundScore scored) players) (getLastRound finished)

    it "deals the next hand only once all four have confirmed" $ do
      let three = confirmBy finished [PlayerThree, PlayerOne, PlayerFour]
      stillToConfirm three `shouldBe` Just [PlayerTwo]
      handsOf three `shouldBe` [0, 0, 0, 0]
      getTricks three `shouldBe` getTricks finished
      let next = confirmBy three [PlayerTwo]
      handsOf next `shouldBe` [12, 12, 12, 12]
      getTricks next `shouldBe` []
      getTrump next `shouldBe` Nothing
      getBid next `shouldBe` Nothing
      dealer next `shouldBe` enumNext (dealer finished)
      getCurrentPlayer next `shouldBe` enumNext (dealer next)
      previousRounds next `shouldBe` previousRounds finished
      summaryFinishedRound (summarize next) `shouldBe` Nothing

    it "ignores a second confirmation from the same player" $ do
      let once = confirmBy finished [PlayerTwo]
      reducerSafe once (PlayerTwo, Confirm) `shouldBe` Right once

    it "rejects every other action while waiting" $ do
      let waiting = confirmBy finished [PlayerOne]
      let card = FaceCard Hearts Ace
      let actions = [Deal, BidPass, Bid 30, PickTrump Spades, Play card, GameAction.Discard [], PassCards []]
      mapM_
        (\move -> reducerSafe waiting move `shouldSatisfy` either (const True) (const False))
        [(player, action) | player <- players, action <- actions]

    it "ignores a confirmation when no round is waiting" $
      reducerSafe trumpPicked (PlayerOne, Confirm) `shouldBe` Right trumpPicked

  describe "playing again" $ do
    let trumpPicked = playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
    -- Teams one/three were far enough ahead before this round to have won it.
    let lead = ((PlayerOne, 25), Map.fromList [(PlayerOne, 400)])
    let lastRound = playAllTricks (playAllDiscards trumpPicked)
    let won = lastRound {previousRounds = previousRounds lastRound <> [lead], playersByConnId = seated}
    let confirmBy = foldl (\state player -> reducer state (player, Confirm))
    let stillToConfirm = fmap finishedStillToConfirm . summaryFinishedRound . summarize
    let handsOf state = map (length . (`getHand` state)) players

    it "starts with all four still to confirm" $ do
      getGameOver won `shouldBe` True
      stillToConfirm won `shouldBe` Just players

    it "resets nothing before the fourth confirmation" $ do
      let three = confirmBy won [PlayerThree, PlayerOne, PlayerFour]
      stillToConfirm three `shouldBe` Just [PlayerTwo]
      previousRounds three `shouldBe` previousRounds won
      getTricks three `shouldBe` getTricks won
      getWinner three `shouldBe` getWinner won
      handsOf three `shouldBe` [0, 0, 0, 0]

    it "resets the scores and deals a new game once all four have confirmed" $ do
      let next = confirmBy won players
      previousRounds next `shouldBe` []
      getTotalScore next `shouldBe` (0, 0)
      getWinner next `shouldBe` Nothing
      handsOf next `shouldBe` [12, 12, 12, 12]
      length (getKitty next) `shouldBe` 5
      getTricks next `shouldBe` []
      getTrump next `shouldBe` Nothing
      getBid next `shouldBe` Nothing
      summaryFinishedRound (summarize next) `shouldBe` Nothing

    it "keeps the seats and passes the deal on" $ do
      let next = confirmBy won players
      playersByConnId next `shouldBe` seated
      dealer next `shouldBe` enumNext (dealer won)
      getCurrentPlayer next `shouldBe` enumNext (dealer next)

    it "does not reset again on a late or repeated confirmation" $ do
      let next = confirmBy won players
      mapM_ (\player -> reducerSafe next (player, Confirm) `shouldBe` Right next) players

    it "ignores a second confirmation from the same player" $ do
      let once = confirmBy won [PlayerTwo]
      reducerSafe once (PlayerTwo, Confirm) `shouldBe` Right once

    it "rejects every other action while waiting" $ do
      let waiting = confirmBy won [PlayerOne]
      let actions = [Deal, BidPass, Bid 30, PickTrump Spades, Play (FaceCard Hearts Ace), GameAction.Discard [], PassCards []]
      mapM_
        (\move -> reducerSafe waiting move `shouldSatisfy` either (const True) (const False))
        [(player, action) | player <- players, action <- actions]

  describe "passing cards" $ do
    let trumpPicked = playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
    let pass cards = reducerSafe trumpPicked (PlayerFour, PassCards cards)
    let notHeld = Left "You can only pass cards in your hand."
    -- anything but the joker, which has a rule of its own
    let ownCard = head $ filter (/= Joker) (getHand PlayerFour trumpPicked)
    let opponentsCard = head $ filter (/= Joker) (getHand PlayerOne trumpPicked)

    it "cannot pass a card another player holds" $ do
      pass [opponentsCard] `shouldBe` notHeld

    it "cannot pass an unheld card along with a held one" $ do
      pass [ownCard, opponentsCard] `shouldBe` notHeld

    it "cannot pass the same card twice in one request" $ do
      pass [ownCard, ownCard] `shouldBe` Left "You cannot pass the same card more than once."

    describe "only excess trump, before the first card" $ do
      let hearts = map (FaceCard Hearts)
      -- eight trump, counting the opposite five and the joker
      let trumps = hearts [Ace, King, Nine, Three, Four, Six] ++ [FaceCard Diamonds Five, Joker]
      let others = map (FaceCard Clubs) [Two, Three]
      let holding cards = trumpPicked {hands = Map.insert PlayerFour cards (hands trumpPicked)}
      let state = holding (trumps ++ others)
      let passFrom s cards = reducerSafe s (PlayerFour, PassCards cards)
      let sizes = fmap (\s -> (length (getHand PlayerFour s), length (getHand PlayerTwo s)))
      let partnerSize = length (getHand PlayerTwo state)
      let notEnough = Left "You can only pass cards if you hold more than six trump."
      let notTrump = Left "You can only pass trump."
      let tooMany = Left "You must keep at least six trump."
      let started = Left "You cannot pass cards after the first card has been played."

      it "passes excess trump, including the joker and the opposite five" $ do
        sizes (passFrom state [Joker, FaceCard Diamonds Five]) `shouldBe` Right (8, partnerSize + 2)

      it "cannot pass with six or fewer trump" $ do
        let six = holding (take 6 trumps ++ others)
        passFrom six [FaceCard Hearts Three] `shouldBe` notEnough
        passFrom six [] `shouldBe` notEnough

      it "cannot pass a card that is not trump" $ do
        passFrom state [FaceCard Clubs Two] `shouldBe` notTrump
        passFrom state [FaceCard Hearts Three, FaceCard Clubs Two] `shouldBe` notTrump

      it "cannot pass so many that fewer than six trump remain" $ do
        passFrom state (hearts [Three, Four, Six]) `shouldBe` tooMany
        let once = passFrom state (hearts [Three])
        sizes (once >>= (`passFrom` hearts [Four])) `shouldBe` Right (8, partnerSize + 2)
        (once >>= (`passFrom` hearts [Four, Six])) `shouldBe` tooMany

      it "allows discarding and passing in either order" $ do
        let discard s = reducerSafe s (PlayerFour, GameAction.Discard others)
        let passExcess s = passFrom s (hearts [Three, Four])
        sizes (discard state >>= passExcess) `shouldBe` Right (6, partnerSize + 2)
        sizes (passExcess state >>= discard) `shouldBe` Right (6, partnerSize + 2)

      it "cannot pass once a card is in play or a trick has been taken" $ do
        let card = FaceCard Spades Two
        let inPlay = state {cardsInPlay = Map.singleton PlayerOne card}
        let taken = state {tricks = [Map.singleton PlayerOne card]}
        passFrom inPlay (hearts [Three]) `shouldBe` started
        passFrom taken (hearts [Three]) `shouldBe` started

  describe "discarding" $ do
    it "cannot discard a trump worth points, if you must discard trump" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let diamonds = map (FaceCard Diamonds) faces
      let clubs = map (FaceCard Clubs) faces
      let spades = map (FaceCard Spades) faces
      let hearts = map (FaceCard Hearts) faces
      let newHands =
            Map.fromList
              [ (PlayerOne, drop 1 diamonds),
                (PlayerTwo, drop 1 clubs),
                (PlayerThree, drop 1 spades),
                (PlayerFour, drop 1 hearts)
              ]
      let state = (playGame actions) {hands = newHands, trump = Just Hearts}
      getCurrentPlayer state `shouldBe` PlayerFour
      let nineOfHearts = FaceCard Hearts Nine
      List.find (== nineOfHearts) (getHand PlayerFour state) `shouldBe` Just nineOfHearts

      let discardedPoints = reducerSafe state (PlayerFour, GameAction.Discard [FaceCard Hearts Nine])
      discardedPoints `shouldBe` Left "cannot discard trump worth points!"

      let discardedNoPoints = reducerSafe state (PlayerFour, GameAction.Discard [FaceCard Hearts Three])
      getHand PlayerFour <$> discardedNoPoints `shouldBe` Right (drop 2 hearts)

    it "cannot pass the joker if you do not have the ace" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts), (PlayerFour, GameAction.Discard [])]
      let state = playGame actions
      let playerWithJoker = List.find (\p -> Set.member Joker (Set.fromList (getHand p state))) players
      playerWithJoker `shouldBe` Just PlayerOne
      let playerWithAce = List.find (\p -> Set.member (FaceCard Hearts Ace) (Set.fromList (getHand p state))) players
      playerWithAce `shouldBe` Just PlayerThree

      getCurrentPlayer state `shouldBe` PlayerFour

      let statePassed = reducerSafe state (PlayerOne, PassCards [Joker])
      statePassed `shouldNotBe` Right state
      statePassed `shouldBe` Left "You cannot pass the joker if you do not have the ace."

    it "can pass the joker if you have the ace" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let diamonds = map (FaceCard Diamonds) faces
      let clubs = map (FaceCard Clubs) faces
      let spades = map (FaceCard Spades) faces
      let hearts = map (FaceCard Hearts) faces
      let newHands =
            Map.fromList
              [ (PlayerOne, drop 1 diamonds),
                (PlayerTwo, drop 1 clubs),
                (PlayerThree, drop 1 spades),
                (PlayerFour, drop 1 hearts ++ [Joker])
              ]
      let state = (playGame actions) {hands = newHands, trump = Just Hearts}
      let playerWithJoker = List.find (\p -> Set.member Joker (Set.fromList (getHand p state))) players
      playerWithJoker `shouldBe` Just PlayerFour
      let playerWithAce = List.find (\p -> Set.member (FaceCard Hearts Ace) (Set.fromList (getHand p state))) players
      playerWithAce `shouldBe` Just PlayerFour

      getCurrentPlayer state `shouldBe` PlayerFour

      let statePassed = reducerSafe state (PlayerFour, PassCards [Joker])
      statePassed `shouldNotBe` Right state
      Set.member Joker <$> Set.fromList <$> getHand PlayerTwo <$> statePassed `shouldBe` Right True
      Set.member Joker <$> Set.fromList <$> getHand PlayerFour <$> statePassed `shouldBe` Right False

    it "cannot discard to less than 6 cards" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let state = playGame actions
      let player = getCurrentPlayer state
      let hand = getHand player state
      let cardsToDiscard = filter (\c -> cardScore Hearts c == 0) hand
      let stateDiscarded = reducerSafe state (player, GameAction.Discard cardsToDiscard)

      stateDiscarded `shouldBe` Left "You must keep at least six cards in your hand."

    it "can discard to more than 6 cards" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let state = playGame actions
      let player = getCurrentPlayer state
      let hand = getHand player state
      let cardsToDiscard = take 5 $ filter (\c -> cardScore Hearts c == 0) hand
      let stateDiscarded = reducerSafe state (player, GameAction.Discard cardsToDiscard)

      Set.fromList . getHand player <$> stateDiscarded `shouldBe` Right (Set.difference (Set.fromList hand) (Set.fromList cardsToDiscard))

    describe "cards not in the hand" $ do
      let trumpPicked = playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let discard cards = reducerSafe trumpPicked (PlayerFour, GameAction.Discard cards)
      let hand = getHand PlayerFour trumpPicked
      let unheld = filter (`notElem` hand) deck
      let ownCard = head $ filter (\c -> cardScore Hearts c == 0) hand
      let unheldCard = head $ filter (\c -> cardScore Hearts c == 0) unheld
      let unheldPointTrump = head $ filter (\c -> cardScore Hearts c > 0) unheld
      let outcome = fmap (\s -> (Set.fromList (getHand PlayerFour s), discarded s))
      let onlyOwnCard = Right (Set.delete ownCard (Set.fromList hand), [ownCard])

      it "records only the cards removed from the hand" $ do
        outcome (discard [ownCard, unheldCard]) `shouldBe` onlyOwnCard

      it "records a card listed twice only once" $ do
        outcome (discard [ownCard, ownCard]) `shouldBe` onlyOwnCard

      it "ignores an unheld trump worth points" $ do
        outcome (discard [ownCard, unheldPointTrump]) `shouldBe` onlyOwnCard

      it "does not count unheld cards against the six that must be kept" $ do
        let spare = take (length hand - 6) $ filter (\c -> cardScore Hearts c == 0) hand
        length . getHand PlayerFour <$> discard (spare ++ [unheldCard]) `shouldBe` Right 6

    describe "once card play has started" $ do
      let trumpPicked = playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let shed = playAllDiscards trumpPicked
      let started = Left "You cannot discard cards after the first card has been played."
      -- naming no held card is what used to succeed and change nothing
      let rejects state =
            mapM_
              ( \player -> do
                  reducerSafe state (player, GameAction.Discard []) `shouldBe` started
                  reducerSafe state (player, GameAction.Discard (take 1 (getHand player state))) `shouldBe` started
              )
              players

      it "rejects a discard while the first card is in play" $ do
        let inPlay = playTurn shed
        Map.size (cardsInPlay inPlay) `shouldBe` 1
        rejects inPlay

      it "rejects a discard once a trick has been taken" $ do
        let taken = playTrickRound shed
        cardsInPlay taken `shouldBe` Map.empty
        length (tricks taken) `shouldBe` 1
        rejects taken

      it "allows discarding again in the next round" $ do
        let nextRound = confirmAll (playAllTricks shed)
        let bidding = reducer nextRound (getCurrentPlayer nextRound, Bid 126)
        let picked = reducer bidding (getCurrentPlayer bidding, PickTrump Hearts)
        reducerSafe picked (getCurrentPlayer picked, GameAction.Discard []) `shouldSatisfy` isRight

  describe "tricking" $ do
    it "winner of the trick should become controlling player" $ do
      let state = playAllDiscards $ playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      state `shouldSatisfy` getAllPlayersDiscarded

      let state2 = playTrickRound state
      (length . tricks) state2 `shouldBe` 1
      let trick2 = (head . tricks) state2
      let led2 = Map.lookup (getCurrentPlayer state) trick2
      let (winner, _) = scoreTrick (Maybe.fromMaybe Hearts $ trump state2) led2 trick2
      getCurrentPlayer state2 `shouldBe` winner

      let state3 = playTrickRound state2
      (length . tricks) state3 `shouldBe` 2
      let trick3 = (head . tricks) state3
      let led3 = Map.lookup (getCurrentPlayer state2) trick3
      let (winner, _) = scoreTrick (Maybe.fromMaybe Hearts $ trump state3) led3 trick3
      getCurrentPlayer state3 `shouldBe` winner

    describe "a trick with no trump" $ do
      -- Hearts are trump and PlayerFour leads, after the first trick of the
      -- round so that leading off trump is allowed.
      let trickWinner led second third fourth =
            getCurrentPlayer $
              playGameFrom
                initialGameState
                  { trump = Just Hearts,
                    playerInControl = PlayerFour,
                    tricks = [Map.singleton PlayerFour (FaceCard Hearts Ace)],
                    hands =
                      Map.fromList
                        [ (PlayerFour, [led, FaceCard Spades Three]),
                          (PlayerOne, [second, FaceCard Spades Four]),
                          (PlayerTwo, [third, FaceCard Spades Six]),
                          (PlayerThree, [fourth, FaceCard Spades Seven])
                        ]
                  }
                [ (PlayerFour, Play led),
                  (PlayerOne, Play second),
                  (PlayerTwo, Play third),
                  (PlayerThree, Play fourth)
                ]

      it "is won by the highest card of the suit led" $
        trickWinner (FaceCard Clubs Seven) (FaceCard Diamonds King) (FaceCard Clubs Nine) (FaceCard Spades Two)
          `shouldBe` PlayerTwo

      it "is not tied by an equal face of another suit" $
        trickWinner (FaceCard Spades Nine) (FaceCard Clubs Nine) (FaceCard Diamonds Nine) (FaceCard Clubs Two)
          `shouldBe` PlayerFour

    it "must lead trump on the first round" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let state = playAllDiscards $ playGame actions
      state `shouldSatisfy` getAllPlayersDiscarded
      let hand = getHand PlayerFour state

      let notTrump = head $ filter (not . (isTrump Hearts)) hand
      let playedNotTrump = reducerSafe state (PlayerFour, Play notTrump)
      playedNotTrump `shouldBe` Left "You must lead with trump on the first round."

      let trump = head $ filter (isTrump Hearts) hand
      let playedTrump = reducerSafe state (PlayerFour, Play trump)
      playedTrump `shouldSatisfy` isRight

    it "can't play a card until trump is declared and all players have discarded" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass)]
      let state = playGame actions
      let card = Prelude.head $ getHand PlayerFour state
      reducerSafe state (PlayerFour, Play card) `shouldBe` Left "You cannot play a card until trump is selected."

      let stateTrump = reducer state (PlayerFour, PickTrump Hearts)
      getTrump stateTrump `shouldBe` Just Hearts

      let stateNotDoneDiscarding = reducerSafe stateTrump (PlayerFour, Play card)
      stateNotDoneDiscarding `shouldBe` Left "You cannot play a card until everyone has discarded."

      let stateDiscarded = playAllDiscards stateTrump
      let card' = Prelude.head $ getHand PlayerFour stateDiscarded
      let statePlayed = reducerSafe stateDiscarded (PlayerFour, Play card')
      getCardInPlay PlayerFour <$> statePlayed `shouldBe` Right (Just card')

    it "disallows playing a card not in the player's hand" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let state = playAllDiscards $ playGame actions
      getCurrentPlayer state `shouldBe` PlayerFour
      -- a trump, so that not holding it is the only thing wrong with the play
      let notYourCard = Prelude.head $ filter (isTrump Hearts) (getHand PlayerOne state)

      reducerSafe state (PlayerFour, Play notYourCard)
        `shouldBe` Left "You cannot play a card that is not in your hand."

    it "cannot play a second card in a trick because the turn has passed on" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let state = playAllDiscards $ playGame actions
      let card = Prelude.head $ getHand PlayerFour state
      let state1 = reducer state (PlayerFour, Play card)
      -- sanity check there's a card in play
      getCardInPlay PlayerFour state1 `shouldBe` Just card

      -- now try to play another card
      let card2 = Prelude.head $ getHand PlayerFour state1
      card2 /= card `shouldBe` True
      reducerSafe state1 (PlayerFour, Play card2) `shouldBe` Left "It is not your turn!"

    it "playing a card puts it in play and removes it from your hand" $ do
      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]
      let state = playAllDiscards $ playGame actions
      let card = Prelude.head $ getHand PlayerFour state
      let state1 = reducer state (PlayerFour, Play card)
      getHand PlayerFour state1 `shouldSatisfy` (not . any (card ==))
      getCardInPlay PlayerFour state1 `shouldBe` Just card
      getCurrentPlayer state1 `shouldSatisfy` not . (PlayerFour ==)
      length (getHand PlayerFour state1) `shouldBe` length (getHand PlayerFour state) - 1

    let getNotTrump = \state player -> Prelude.head $ filter (not . (isTrump Hearts)) (getHand player state)
    let getTrump = \state player -> Prelude.head $ filter (isTrump Hearts) (getHand player state)

    it "can play off trump if lead with off trump" $ do
      let state = playTrickRound $ playAllDiscards $ playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]

      getCurrentPlayer state `shouldBe` PlayerFour
      let cardOne = getNotTrump state PlayerFour
      let cardOnePlayed = reducer state (PlayerFour, Play cardOne)
      Map.lookup PlayerFour (cardsInPlay cardOnePlayed) `shouldBe` Just cardOne

      getCurrentPlayer cardOnePlayed `shouldBe` PlayerOne
      let cardTwo =  getNextCardToPlay (trump cardOnePlayed) (getHand PlayerOne cardOnePlayed)
      let cardTwoPlayed = reducer cardOnePlayed (PlayerOne, Play cardTwo)

      getCurrentPlayer cardTwoPlayed `shouldBe` PlayerTwo
      let cardThree = getNotTrump cardTwoPlayed PlayerTwo
      let cardThreePlayed = reducerSafe cardTwoPlayed (PlayerTwo, Play cardThree)
      getCurrentPlayer <$> cardThreePlayed `shouldBe` Right PlayerThree
      cardThreePlayed `shouldSatisfy` isRight
      (\s -> Map.lookup PlayerTwo (cardsInPlay s)) <$> cardThreePlayed `shouldBe` Right (Just cardThree)

    it "cannot play off trump if lead with trump" $ do
      let state = playAllDiscards $ playGame [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass), (PlayerFour, PickTrump Hearts)]

      let cardOne = getTrump state PlayerFour
      let cardOnePlayed = reducer state (PlayerFour, Play cardOne)
      firstCardPlayed cardOnePlayed `shouldBe` Just cardOne

      let cardTwo =  getNextCardToPlay (trump cardOnePlayed) (getHand PlayerOne cardOnePlayed)
      let cardTwoPlayed = reducer cardOnePlayed (PlayerOne, Play cardTwo)
      firstCardPlayed cardTwoPlayed `shouldBe` Just cardOne

      let cardThree = getNotTrump cardTwoPlayed PlayerTwo
      let cardThreePlayed = reducerSafe cardTwoPlayed (PlayerTwo, Play cardThree)
      cardThreePlayed `shouldBe` Left "You cannot play off trump if trump was lead."

    describe "a player with no trump left" $ do
      -- Hearts are trump, PlayerFour leads, and PlayerOne holds only clubs.
      let start =
            initialGameState
              { trump = Just Hearts,
                playerInControl = PlayerFour,
                hands =
                  Map.fromList
                    [ (PlayerFour, map (FaceCard Hearts) [Nine, Three, Four]),
                      (PlayerOne, map (FaceCard Clubs) [Nine, Two, Three]),
                      (PlayerTwo, map (FaceCard Hearts) [King, Six, Seven]),
                      (PlayerThree, map (FaceCard Hearts) [Two, Eight, Ten])
                    ]
              }
      let play actions = foldl (\s action -> s >>= (`reducerSafe` action)) (Right start) actions
      let firstTrick =
            [ (PlayerFour, Play (FaceCard Hearts Nine)),
              (PlayerOne, Play (FaceCard Clubs Nine)),
              (PlayerTwo, Play (FaceCard Hearts King)),
              (PlayerThree, Play (FaceCard Hearts Two))
            ]

      it "may play another suit when trump is led" $
        getCardInPlay PlayerOne <$> play (take 2 firstTrick) `shouldBe` Right (Just (FaceCard Clubs Nine))

      it "completes the trick, which is scored as usual" $ do
        let finished = play firstTrick
        let trick = Map.fromList [(PlayerFour, FaceCard Hearts Nine), (PlayerOne, FaceCard Clubs Nine), (PlayerTwo, FaceCard Hearts King), (PlayerThree, FaceCard Hearts Two)]
        getTricks <$> finished `shouldBe` Right [trick]
        cardsInPlay <$> finished `shouldBe` Right Map.empty
        getCurrentPlayer <$> finished `shouldBe` Right PlayerTwo
        scoreTricks Hearts . getTricks <$> finished `shouldBe` Right (Map.fromList [(PlayerTwo, 35)])

      it "keeps playing in the next trick" $ do
        let secondTrick =
              [ (PlayerTwo, Play (FaceCard Hearts Six)),
                (PlayerThree, Play (FaceCard Hearts Eight)),
                (PlayerFour, Play (FaceCard Hearts Three)),
                (PlayerOne, Play (FaceCard Clubs Two))
              ]
        length . getTricks <$> play (firstTrick ++ secondTrick) `shouldBe` Right 2

    it "plays random full games to completion" prop_full_game

    it "disallows any actions if the game is over" $ property prop_game_over

    it "passing cards because you have too many trump" $ do
      let hand1 = map (FaceCard Hearts) (drop 1 faces)
      let hand2 = map (FaceCard Diamonds) (drop 1 faces)
      let hand3 = map (FaceCard Spades) (drop 1 faces)
      let hand4 = map (FaceCard Clubs) (drop 1 faces)
      let kitty = map (`FaceCard` Two) suits ++ [Joker]

      let actions = [(dealer initialGameState, Deal), (PlayerOne, BidPass), (PlayerTwo, BidPass), (PlayerThree, BidPass)]
      let state' =
            (playGame actions)
              { kitty = kitty,
                hands = Map.fromList [(PlayerOne, hand1), (PlayerTwo, hand2), (PlayerThree, hand3), (PlayerFour, hand4)]
              }
      let state = reducer state' (PlayerFour, PickTrump Clubs)

      getCurrentPlayer state `shouldBe` PlayerFour

      let cardsToPass = [FaceCard Clubs Three, FaceCard Clubs Four, FaceCard Clubs Five]
      let passedState = foldl reducer state [(PlayerFour, PassCards cardsToPass)]
      getHand PlayerTwo passedState `shouldBe` hand2 ++ cardsToPass
      getHand PlayerFour passedState `shouldBe` List.sort (kitty ++ drop 3 hand4)

  describe "calcTotalScore" $ do
    it "total scores for each pair" $ do
      calcTotalScore [] `shouldBe` (0, 0)
      calcTotalScore [((PlayerOne, 25), Map.fromList [(PlayerOne, 60), (PlayerTwo, 0), (PlayerThree, 3), (PlayerFour, 0)])] `shouldBe` (63, 0)
      calcTotalScore [((PlayerOne, 25), Map.fromList [(PlayerOne, 50), (PlayerTwo, 9), (PlayerThree, 3), (PlayerFour, 1)])] `shouldBe` (53, 10)
      calcTotalScore
        [ ((PlayerOne, 25), Map.fromList [(PlayerOne, 60), (PlayerTwo, 0), (PlayerThree, 3), (PlayerFour, 0)]),
          ((PlayerOne, 25), Map.fromList [(PlayerOne, 50), (PlayerTwo, 9), (PlayerThree, 3), (PlayerFour, 1)])
        ]
        `shouldBe` (116, 10)
      calcTotalScore
        [ ((PlayerOne, 25), Map.fromList [(PlayerOne, 60), (PlayerTwo, 0), (PlayerThree, 3), (PlayerFour, 0)]),
          ((PlayerOne, 25), Map.fromList [(PlayerOne, 50), (PlayerTwo, 9), (PlayerThree, 3), (PlayerFour, 1)]),
          ((PlayerOne, 25), Map.fromList [(PlayerOne, 50), (PlayerTwo, 9), (PlayerThree, 3), (PlayerFour, 1)]),
          ((PlayerOne, 25), Map.fromList [(PlayerOne, 31), (PlayerTwo, 32), (PlayerThree, 0), (PlayerFour, 0)])
        ]
        `shouldBe` (200, 52)

    it "records a negative score if a team did not make their bid" $ do
      calcTotalScore
        [((PlayerOne, 63), Map.fromList [(PlayerOne, 50), (PlayerTwo, 9), (PlayerThree, 3), (PlayerFour, 1)])]
        `shouldBe` (-63, 10)
      calcTotalScore
        [((PlayerTwo, 63), Map.fromList [(PlayerOne, 50), (PlayerTwo, 9), (PlayerThree, 3), (PlayerFour, 1)])]
        `shouldBe` (53, -63)

-- game playing helper functions

-- play a trick turn, the current player simply plays the first card in their hand
getNextCardToPlay :: Maybe Suit -> [Card] -> Card
getNextCardToPlay maybeTrump hand = Prelude.head $ trumpCards ++ notTrumpCards
  where
    trumpCards = filter (isTrumpMaybe maybeTrump) hand
    notTrumpCards = filter (not . (isTrumpMaybe maybeTrump)) hand

confirmAll :: GameState -> GameState
confirmAll state = foldl (\s player -> reducer s (player, Confirm)) state players

playTurn :: GameState -> GameState
playTurn state = reducer state (player, Play card)
  where
    player = getCurrentPlayer state
    hand = getHand player state
    card = getNextCardToPlay (trump state) hand

-- play a one trick round
playTrickRound :: GameState -> GameState
playTrickRound state = foldl (\s _ -> playTurn s) state [0 .. 3]

playAllTricks :: GameState -> GameState
playAllTricks state = foldl (\s _ -> playTrickRound s) state [0 .. 11]

-- TODO: prefer to discard higher faced off trump
playDiscard :: GameState -> Player -> GameState
playDiscard state player =
  case getTrump state of
    Nothing -> state -- no trump wtf are we doing?
    Just t ->
      reducer state (player, GameAction.Discard discardedCards)
      where
        -- TODO: there's a bug here i think if you don't have enough non trump cards need to pass
        discardedCards = take (length hand - 6) nonTrumpCards
        nonTrumpCards = filter (not . isTrump t) hand
        hand = getHand player state

playAllDiscards :: GameState -> GameState
playAllDiscards state =
  foldl playDiscard state players

-- Random full games
--
-- The test player below only ever makes legal moves, and picks among them at
-- random. All of its choices, and the deals, come from a single seed.

-- The state at each stage of a round, and the points each player took in it.
data RoundLog = RoundLog
  { logDealt :: !GameState,
    logPicked :: !GameState,
    logShed :: !GameState,
    logScores :: !(Map Player Integer)
  }

-- The rounds in the order played, the state after the last one, and the state
-- once everyone has agreed to play again.
data GameLog = GameLog ![RoundLog] !GameState !GameState

-- Far more rounds than the player above needs to reach 200.
maxRounds :: Int
maxRounds = 200

prop_full_game :: Property
prop_full_game = forAll (choose (minBound, maxBound)) (checkGame . replayGame)

-- Pass a failing seed to this to see the same game again.
replayGame :: Int -> Either String GameLog
replayGame seed = unGen (randomGame (mkStdGen seed)) (mkQCGen seed) 30

checkGame :: Either String GameLog -> Property
checkGame (Left failure) = counterexample failure False
checkGame (Right (GameLog rounds end restarted)) =
  conjoin
    [ counterexample "the points taken in a round do not add up to 63" $
        map (sum . Map.elems . logScores) rounds === map (const 63) rounds,
      counterexample "a player does not hold six cards after shedding" $
        map (handSizes . logShed) rounds === map (const [6, 6, 6, 6]) rounds,
      counterexample "picking trump did not empty the kitty" $
        map (getKitty . logPicked) rounds === map (const []) rounds,
      counterexample "the bid winner does not hold the kitty's five cards" $
        map (handSizes . logPicked) rounds === map (sizesWithKitty . logPicked) rounds,
      counterexample "the bid winner does not have the turn after picking trump" $
        map (Just . getCurrentPlayer . logPicked) rounds
          === map (fmap fst . getBid . logPicked) rounds,
      counterexample "a round did not start with bidding open" $
        map (getBiddingComplete . logDealt) rounds === map (const False) rounds,
      counterexample "the deal did not pass to the left after each round" $
        map (dealer . logDealt) rounds
          === take (length rounds) (List.iterate enumNext (dealer initialGameState)),
      counterexample "bidding did not open to the left of the dealer" $
        map (getCurrentPlayer . logDealt) rounds
          === map (enumNext . dealer . logDealt) rounds,
      counterexample ("the game ended without a winner: " <> show (getTotalScore end)) $
        decided (getTotalScore end),
      counterexample "a round was played after the game had been won" $
        not (any (decided . getTotalScore . logDealt) rounds),
      counterexample "the winner is not the team with the higher score" $
        getWinner end === Just (leading (getTotalScore end)),
      counterexample "playing again did not reset the scores" $
        (previousRounds restarted, getTotalScore restarted, getWinner restarted)
          === ([], (0, 0), Nothing),
      counterexample "playing again did not deal a new hand" $
        (handSizes restarted, length (getKitty restarted), getTricks restarted)
          === ([12, 12, 12, 12], 5, []),
      counterexample "playing again did not keep the seats" $
        playersByConnId restarted === seated,
      counterexample "the deal did not pass to the left for the new game" $
        (dealer restarted, getCurrentPlayer restarted)
          === (enumNext (dealer end), enumNext (enumNext (dealer end)))
    ]
  where
    -- Restated here rather than taken from the game, to check it against.
    decided (odds, evens) = max odds evens >= 200 && odds /= evens
    leading (odds, evens) = if odds > evens then TeamOneThree else TeamTwoFour

handSizes :: GameState -> [Int]
handSizes state = map (length . (`getHand` state)) players

sizesWithKitty :: GameState -> [Int]
sizesWithKitty state =
  [if Just player == fmap fst (getBid state) then 17 else 12 | player <- players]

-- Someone in every seat, so that losing the seats would show.
seated :: Map String Player
seated = Map.fromList (zip ["north", "east", "south", "west"] players)

randomGame :: StdGen -> Gen (Either String GameLog)
randomGame gen =
  either (pure . Left) (playRounds maxRounds []) $
    reducerSafe initialGameState {g = gen, playersByConnId = seated} (dealer initialGameState, Deal)

playRounds :: Int -> [RoundLog] -> GameState -> Gen (Either String GameLog)
playRounds roundsLeft played state
  | roundsLeft == 0 = pure (Left ("the game did not end in " <> show maxRounds <> " rounds"))
  | otherwise =
    playRound state `andThen` \(logged, end) ->
      let rounds = logged : played
          finish = fmap (GameLog (reverse rounds) end) <$> confirmRound end
       in if getGameOver end
            then finish
            else confirmRound end `andThen` playRounds (roundsLeft - 1) rounds

-- The move limits only guard against a player or game that makes no progress.
playRound :: GameState -> Gen (Either String (RoundLog, GameState))
playRound dealt =
  playUntil 100 getBiddingComplete chooseBid dealt
    `andThen` playUntil 1 (isJust . getTrump) chooseTrump
    `andThen` \picked ->
      playUntil 200 getAllPlayersDiscarded chooseShed picked `andThen` \shed ->
        playUntil 24 isScored choosePlay shed `andThen` \end ->
          case getLastRound end of
            Nothing -> pure (Left "the round was not scored")
            Just (_, scores) ->
              pure (Right (RoundLog dealt picked shed scores, end))
  where
    isScored state = length (previousRounds state) > length (previousRounds dealt)

andThen :: Gen (Either e a) -> (a -> Gen (Either e b)) -> Gen (Either e b)
andThen step continue = step >>= either (pure . Left) continue

-- Makes moves until done, failing on the first one the game rejects.
playUntil ::
  Int ->
  (GameState -> Bool) ->
  (GameState -> Gen (Maybe (Player, GameAction))) ->
  GameState ->
  Gen (Either String GameState)
playUntil movesLeft done chooseMove state
  | done state = pure (Right state)
  | movesLeft == 0 = pure (Left ("no progress, stuck at " <> show state))
  | otherwise = chooseMove state >>= maybe noMove apply
  where
    noMove = pure (Left ("no legal move at " <> show state))
    apply move = case reducerSafe state move of
      Left err -> pure (Left (show move <> " was rejected: " <> err))
      Right moved
        | summaryTrick (summarize moved) /= expectedTrick state move ->
          pure (Left (show move <> " gave the wrong trick summary at " <> show state))
        | otherwise -> playUntil (movesLeft - 1) done chooseMove moved

-- Everyone confirms in a random order, some twice, and nothing but the fourth
-- player's confirmation may change the cards or the scores.
confirmRound :: GameState -> Gen (Either String GameState)
confirmRound end = confirmInOrder <$> Test.QuickCheck.shuffle players <*> sublistOf players
  where
    confirmInOrder order eager =
      let (early, final) = List.splitAt 3 order
          repeats = filter (`elem` early) eager
       in foldM confirmOne end (early <> repeats) >>= \waiting ->
            if any (not . null . (`getHand` waiting)) players
              || getTricks waiting /= getTricks end
              || previousRounds waiting /= previousRounds end
              then Left ("the next hand came before everyone confirmed at " <> show waiting)
              else foldM confirmOne waiting final
    confirmOne state player = reducerSafe state (player, Confirm)

-- The trick a move finishes, scored with the card that led it.
expectedTrick :: GameState -> (Player, GameAction) -> Maybe TrickSummary
expectedTrick state (player, Play card)
  | Map.size trick == 4 =
    uncurry TrickSummary . scoreTrickLed <$> getTrump state
  where
    trick = Map.insert player card (cardsInPlay state)
    scoreTrickLed t = scoreTrick t (firstCardPlayed state) trick
expectedTrick _ _ = Nothing

-- Mostly passes and small raises: high bids usually fail, and a game full of
-- failed bids takes a very long time to reach 200.
chooseBid :: GameState -> Gen (Maybe (Player, GameAction))
chooseBid state =
  Just . (,) (getCurrentPlayer state)
    <$> frequency
      ( [(60, pure BidPass), (1, pure (Bid 126))]
          <> [(35, Bid <$> choose (lowest, min 63 (lowest + 5))) | lowest <= 63]
          <> [(4, Bid <$> choose (lowest, 63)) | lowest <= 63]
      )
  where
    lowest = maybe 25 ((+ 1) . snd) (getBid state)

-- Half the time picks the longest suit, so that holding more than six trump,
-- and so passing, comes up often.
chooseTrump :: GameState -> Gen (Maybe (Player, GameAction))
chooseTrump state =
  Just . (,) player . PickTrump <$> oneof [elements suits, pure longest]
  where
    player = getCurrentPlayer state
    held = getKitty state <> getHand player state
    trumpCount suit = length (filter (isTrump suit) held)
    longest = List.maximumBy (comparing trumpCount) suits

-- Any player with too many cards may go next, in any order.
chooseShed :: GameState -> Gen (Maybe (Player, GameAction))
chooseShed state =
  case (getTrump state, filter isOverfull players) of
    (Just t, overfull@(_ : _)) -> do
      player <- elements overfull
      let choices = shedOptions t (getHand player state)
      if null choices
        then pure Nothing
        else Just . (,) player <$> frequency choices
    _ -> pure Nothing
  where
    isOverfull player = length (getHand player state) > 6

-- The legal ways to shed cards: discard any that are worth nothing, or pass
-- excess trump, the joker only along with the ace. Discards are favoured so
-- that partners do not pass the same cards back and forth for long.
shedOptions :: Suit -> [Card] -> [(Int, Gen GameAction)]
shedOptions t hand =
  [(3, GameAction.Discard <$> someOf maxDiscards discardable) | maxDiscards > 0]
    <> [(1, PassCards <$> someOf maxPasses passable) | maxPasses > 0]
  where
    discardable = filter ((== 0) . cardScore t) hand
    maxDiscards = min (length hand - 6) (length discardable)
    hasAce = FaceCard t Ace `elem` hand
    passable = filter (\card -> isTrump t card && (hasAce || card /= Joker)) hand
    maxPasses = length (filter (isTrump t) hand) - 6

-- Between one and n of the cards, chosen at random.
someOf :: Int -> [Card] -> Gen [Card]
someOf n cards = take <$> choose (1, n) <*> Test.QuickCheck.shuffle cards

choosePlay :: GameState -> Gen (Maybe (Player, GameAction))
choosePlay state =
  case legalPlays state (getHand player state) of
    [] -> pure Nothing
    legal -> Just . (,) player . Play <$> elements legal
  where
    player = getCurrentPlayer state

-- Trump must be led to the first trick, and followed when led, by anyone who
-- has some.
legalPlays :: GameState -> [Card] -> [Card]
legalPlays state hand
  | mustPlayTrump && not (null trumpCards) = trumpCards
  | otherwise = hand
  where
    trumpCards = filter (isTrumpMaybe (getTrump state)) hand
    isFirstLead = null (cardsInPlay state) && null (getTricks state)
    trumpWasLed = maybe False (isTrumpMaybe (getTrump state)) (firstCardPlayed state)
    mustPlayTrump = isFirstLead || trumpWasLed
