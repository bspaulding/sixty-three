{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Checks the backend against the sample messages shared with the frontend
-- (contract/messages.json, also checked by frontend/tests/ContractTests.elm).
module ContractSpec (spec) where

import Card
import Confirmations
import Data.Aeson
import Data.Foldable (for_)
import qualified Data.Map as Map
import GHC.Generics
import GameAction
import GameState
import Player
import PlayerView
import Seat
import SocketRequest
import SocketResponse
import System.Random (mkStdGen)
import Test.Hspec
import Token

data Contract = Contract
  { serverMessages :: Map.Map String Value,
    clientRequests :: Map.Map String Value
  }
  deriving (Generic)

instance FromJSON Contract

-- | Relative to backend/, where `stack test` runs.
loadContract :: IO Contract
loadContract = eitherDecodeFileStrict "../contract/messages.json" >>= either fail pure

spec :: Spec
spec = beforeAll loadContract $ do
  describe "server messages" $ do
    it "has an expected message for every sample" $ \contract ->
      Map.keys (serverMessages contract) `shouldBe` Map.keys expectedMessages

    for_ (Map.toList expectedMessages) $ \(sampleName, message) ->
      it ("encodes " ++ sampleName) $ \contract ->
        -- `encode` rather than `toJSON`: it is what the server sends
        decode (encode message) `shouldBe` Map.lookup sampleName (serverMessages contract)

  describe "client requests" $ do
    it "has an expected request for every sample" $ \contract ->
      Map.keys (clientRequests contract) `shouldBe` Map.keys expectedRequests

    for_ (Map.toList expectedRequests) $ \(sampleName, request) ->
      it ("decodes " ++ sampleName) $ \contract ->
        fmap fromJSON (Map.lookup sampleName (clientRequests contract))
          `shouldBe` Just (Success request)

expectedMessages :: Map.Map String (SocketResponse PlayerView)
expectedMessages =
  Map.fromList
    [ ("identifyConnection", IdentifyConnection "conn-1"),
      ("errorResponse", ErrorResponse "You are not in a room!"),
      ("joinedRoom", JoinedRoom "abcd" (Map.fromList [("conn-1", "Ada"), ("conn-2", "Grace")]) [Departure "conn-3" "Joan"]),
      ("playerJoinedRoom", PlayerJoinedRoom "conn-2" "Grace"),
      ("playerNameChanged", PlayerNameChanged "conn-1" "Ada"),
      ("stateNewGame", State (viewFor "conn-1" initialGameState)),
      ("stateMidRound", State (viewFor "conn-2" midRoundState)),
      ("stateTrickTaken", State (viewFor "conn-1" trickTakenState)),
      ("stateRoundOver", State (viewFor "conn-1" roundOverState)),
      ("stateGameWon", State (viewFor "conn-1" gameWonState)),
      ("sessionToken", SessionToken (Token "secret-1")),
      ("resumedInGame", Resumed (Snapshot "conn-1" (Just "abcd") (Map.fromList [("conn-1", "Ada"), ("conn-2", "Grace")]) (Just (viewFor "conn-1" trickTakenState)) [] twoSeated)),
      ("resumedBeforeRoom", Resumed (Snapshot "conn-1" Nothing (Map.fromList [("conn-1", "Ada")]) Nothing [] [])),
      ("resumeRejected", ResumeRejected),
      ("sessionTakenOver", SessionTakenOver),
      ("playerLeftRoom", PlayerLeftRoom "conn-2" []),
      ("playerLeftGame", PlayerLeftRoom "conn-2" [Departure "conn-2" "Grace"]),
      ("resumedAfterDeparture", Resumed (Snapshot "conn-1" (Just "abcd") (Map.fromList [("conn-1", "Ada")]) (Just (viewFor "conn-1" midRoundState)) [Departure "conn-2" "Grace"] [PersonSeat "conn-1", CpuSeat, CpuSeat, CpuSeat])),
      ("leftRoom", LeftRoom),
      ("seatsChanged", SeatsChanged twoSeated),
      ("connectionsChanged", ConnectionsChanged ["conn-2"])
    ]

twoSeated :: [Seat]
twoSeated = [PersonSeat "conn-1", PersonSeat "conn-2", CpuSeat, CpuSeat]

-- | Both teams passed 200 in the same round, teams two/four by more, and
-- PlayerTwo has agreed to play again.
gameWonState :: GameState
gameWonState =
  trickTakenState
    { roundOver = confirm PlayerTwo noConfirmations,
      previousRounds =
        [((PlayerOne, 25), Map.fromList [(PlayerOne, 205), (PlayerTwo, 210)])]
    }

-- | The last card of a round has been played and PlayerTwo has confirmed.
roundOverState :: GameState
roundOverState =
  trickTakenState
    { roundOver = confirm PlayerTwo noConfirmations,
      previousRounds =
        [((PlayerTwo, 30), Map.fromList [(PlayerOne, 23), (PlayerTwo, 40)])]
    }

midRoundState :: GameState
midRoundState =
  GameState
    { dealer = PlayerFour,
      currentBid = Just (PlayerTwo, 30),
      bidPassed = Map.fromList [(PlayerOne, True), (PlayerThree, True), (PlayerFour, True)],
      hands =
        Map.fromList
          [ (PlayerOne, map (FaceCard Hearts) [Two, Three, Four]),
            (PlayerTwo, map (FaceCard Diamonds) [Five, Six, Seven, Eight]),
            (PlayerThree, map (FaceCard Clubs) [Nine, Ten, Jack]),
            (PlayerFour, map (FaceCard Spades) [Queen, King, Ace])
          ],
      kitty = [FaceCard Clubs Two],
      tricks = [Map.fromList [(PlayerOne, FaceCard Hearts Ace), (PlayerTwo, FaceCard Hearts King)]],
      playerInControl = PlayerTwo,
      firstCardPlayed = Just Joker,
      cardsInPlay = Map.fromList [(PlayerTwo, Joker)],
      discarded = [FaceCard Spades Two],
      trump = Just Spades,
      previousRounds =
        [ ( (PlayerOne, 25),
            Map.fromList [(PlayerOne, 20), (PlayerTwo, 5), (PlayerThree, 7), (PlayerFour, 0)]
          )
        ],
      roundOver = Nothing,
      playersByConnId =
        Map.fromList
          [("conn-1", PlayerOne), ("conn-2", PlayerTwo), (cpuConnId 3, PlayerThree), (cpuConnId 4, PlayerFour)],
      g = mkStdGen 0
    }

trickTakenState :: GameState
trickTakenState =
  initialGameState
    { currentBid = Just (PlayerTwo, 30),
      tricks =
        [ Map.fromList
            [ (PlayerOne, FaceCard Hearts Ace),
              (PlayerTwo, FaceCard Spades King),
              (PlayerThree, FaceCard Hearts Two),
              (PlayerFour, Joker)
            ]
        ],
      playerInControl = PlayerTwo,
      trump = Just Spades
    }

expectedRequests :: Map.Map String (SocketRequest GameAction)
expectedRequests =
  Map.fromList
    [ ("resume", Resume (ResumeRequest (Token "secret-1") "tab-1" True)),
      ("createRoom", CreateRoom),
      ("joinRoom", JoinRoom "abcd"),
      ("setPlayerName", SetPlayerName "Ada"),
      ("initRoom", InitRoom "abcd"),
      ("leaveRoom", LeaveRoom "abcd"),
      ("swapSeats", SwapSeats (SwapRequest "abcd" 2 3)),
      ("deal", GameAction Deal),
      ("bidPass", GameAction BidPass),
      ("bid", GameAction (Bid 25)),
      ("playFaceCard", GameAction (Play (FaceCard Diamonds Ace))),
      ("playJoker", GameAction (Play Joker)),
      ("pickTrumpHearts", GameAction (PickTrump Hearts)),
      ("pickTrumpDiamonds", GameAction (PickTrump Diamonds)),
      ("pickTrumpClubs", GameAction (PickTrump Clubs)),
      ("pickTrumpSpades", GameAction (PickTrump Spades)),
      ("discard", GameAction (Discard (Joker : map (FaceCard Hearts) [Two ..]))),
      ("passCards", GameAction (PassCards [FaceCard Clubs King, Joker])),
      ("confirm", GameAction Confirm)
    ]
