module ContractTests exposing (all)

{-| Checks the frontend against the sample messages shared with the backend
(contract/messages.json, also checked by backend/test/ContractSpec.hs).
-}

import Card exposing (Card(..))
import ContractSamples
import Dict
import Expect
import Face exposing (Face(..))
import GameAction exposing (GameAction(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Json.Decode as D
import Suit exposing (Suit(..))
import Team exposing (Team(..))
import Test exposing (..)
import WSMessage exposing (Request(..), Seat(..), WSMessage(..))


all : Test
all =
    describe "contract/messages.json"
        [ describe "server messages" <|
            coversEverySample "serverMessages" expectedMessages
                :: List.map testDecodes expectedMessages
        , describe "client requests" <|
            coversEverySample "clientRequests" expectedRequests
                :: List.map testEncodes expectedRequests
        ]


coversEverySample : String -> List ( String, a ) -> Test
coversEverySample section expected =
    test ("has an expectation for every sample in " ++ section) <|
        \_ ->
            ContractSamples.messages
                |> D.decodeString (D.field section (D.keyValuePairs D.value))
                |> Result.map (List.map Tuple.first >> List.sort)
                |> Expect.equal (Ok (List.sort (List.map Tuple.first expected)))


testDecodes : ( String, WSMessage ) -> Test
testDecodes ( name, message ) =
    test ("decodes " ++ name) <|
        \_ ->
            ContractSamples.messages
                |> D.decodeString (D.at [ "serverMessages", name ] WSMessage.socketDecoder)
                |> Expect.equal (Ok message)


testEncodes : ( String, Request ) -> Test
testEncodes ( name, request ) =
    test ("encodes " ++ name) <|
        \_ ->
            WSMessage.encodeRequest request
                |> D.decodeValue jsonDecoder
                |> Expect.equal
                    (D.decodeString (D.at [ "clientRequests", name ] jsonDecoder) ContractSamples.messages)



-- Elm's `==` is not reliable on raw JSON values, so compare them as a tree.


type Json
    = JsonNull
    | JsonBool Bool
    | JsonNumber Float
    | JsonString String
    | JsonArray (List Json)
    | JsonObject (List ( String, Json ))


jsonDecoder : D.Decoder Json
jsonDecoder =
    D.oneOf
        [ D.null JsonNull
        , D.map JsonBool D.bool
        , D.map JsonNumber D.float
        , D.map JsonString D.string
        , D.map JsonArray (D.list (D.lazy (\_ -> jsonDecoder)))
        , D.map (List.sortBy Tuple.first >> JsonObject) (D.keyValuePairs (D.lazy (\_ -> jsonDecoder)))
        ]



-- Expectations


expectedMessages : List ( String, WSMessage )
expectedMessages =
    [ ( "identifyConnection", IdentifyConnection "conn-1" )
    , ( "errorResponse", ErrorResponse "You are not in a room!" )
    , ( "joinedRoom", JoinedRoomResponse "abcd" (Dict.fromList [ ( "conn-1", "Ada" ), ( "conn-2", "Grace" ) ]) [ { connId = "conn-3", name = "Joan" } ] )
    , ( "playerJoinedRoom", PlayerJoinedRoom "conn-2" "Grace" )
    , ( "playerNameChanged", PlayerNameChanged "conn-1" "Ada" )
    , ( "stateNewGame", State newGameState )
    , ( "stateMidRound", State midRoundState )
    , ( "stateTrickTaken", State trickTakenState )
    , ( "stateRoundOver", State roundOverState )
    , ( "stateGameWon", State gameWonState )
    , ( "sessionToken", SessionToken "secret-1" )
    , ( "resumedInGame"
      , Resumed
            { connId = "conn-1"
            , roomId = Just "abcd"
            , playerNamesById = Dict.fromList [ ( "conn-1", "Ada" ), ( "conn-2", "Grace" ) ]
            , state = Just trickTakenState
            , departed = []
            , seats = twoSeated
            }
      )
    , ( "resumedBeforeRoom"
      , Resumed
            { connId = "conn-1"
            , roomId = Nothing
            , playerNamesById = Dict.fromList [ ( "conn-1", "Ada" ) ]
            , state = Nothing
            , departed = []
            , seats = []
            }
      )
    , ( "resumedAfterDeparture"
      , Resumed
            { connId = "conn-1"
            , roomId = Just "abcd"
            , playerNamesById = Dict.fromList [ ( "conn-1", "Ada" ) ]
            , state = Just { midRoundState | playerInControl = PlayerTwo, hands = Dict.fromList [ ( "PlayerOne", List.map (FaceCard Hearts) [ Two, Three, Four ] ) ] }
            , departed = [ { connId = "conn-2", name = "Grace" } ]
            , seats = [ PersonSeat "conn-1", CpuSeat, CpuSeat, CpuSeat ]
            }
      )
    , ( "playerLeftRoom", PlayerLeftRoom "conn-2" [] )
    , ( "playerLeftGame", PlayerLeftRoom "conn-2" [ { connId = "conn-2", name = "Grace" } ] )
    , ( "leftRoom", LeftRoom )
    , ( "seatsChanged", SeatsChanged twoSeated )
    , ( "connectionsChanged", ConnectionsChanged [ "conn-2" ] )
    , ( "resumeRejected", ResumeRejected )
    , ( "sessionTakenOver", SessionTakenOver )
    ]


twoSeated : List Seat
twoSeated =
    [ PersonSeat "conn-1", PersonSeat "conn-2", CpuSeat, CpuSeat ]


newGameState : GameState
newGameState =
    { playerInControl = PlayerOne
    , hands = Dict.empty
    , handSizes = Dict.empty
    , cardsInPlay = Dict.empty
    , trump = Nothing
    , currentBid = Nothing
    , playersByConnId = Dict.empty
    , bidPassed = Dict.empty
    , tricks = []
    , previousRounds = []
    , summary = { teamScores = ( 0, 0 ), winner = Nothing, trick = Nothing, finishedRound = Nothing }
    }


gameWonState : GameState
gameWonState =
    { trickTakenState
        | previousRounds =
            [ ( ( PlayerOne, 25 ), [ ( "PlayerOne", 205 ), ( "PlayerTwo", 210 ) ] ) ]
        , summary =
            { teamScores = ( 205, 210 )
            , winner = Just TeamTwoFour
            , trick = Just { takenBy = PlayerTwo, trickPoints = 40 }
            , finishedRound =
                Just { roundScores = ( 205, 210 ), stillToConfirm = [ PlayerOne, PlayerThree, PlayerFour ] }
            }
    }


roundOverState : GameState
roundOverState =
    { trickTakenState
        | previousRounds =
            [ ( ( PlayerTwo, 30 ), [ ( "PlayerOne", 23 ), ( "PlayerTwo", 40 ) ] ) ]
        , summary =
            { teamScores = ( 23, 40 )
            , winner = Nothing
            , trick = Just { takenBy = PlayerTwo, trickPoints = 40 }
            , finishedRound =
                Just { roundScores = ( 23, 40 ), stillToConfirm = [ PlayerOne, PlayerThree, PlayerFour ] }
            }
    }


midRoundState : GameState
midRoundState =
    { playerInControl = PlayerTwo
    , hands =
        Dict.fromList
            [ ( "PlayerTwo", List.map (FaceCard Diamonds) [ Five, Six, Seven, Eight ] ) ]
    , handSizes =
        Dict.fromList [ ( "PlayerOne", 3 ), ( "PlayerTwo", 4 ), ( "PlayerThree", 3 ), ( "PlayerFour", 3 ) ]
    , cardsInPlay = Dict.fromList [ ( "PlayerTwo", Joker ) ]
    , trump = Just Spades
    , currentBid = Just ( PlayerTwo, 30 )
    , playersByConnId =
        Dict.fromList
            [ ( "conn-1", PlayerOne ), ( "conn-2", PlayerTwo ), ( "cpu-3", PlayerThree ), ( "cpu-4", PlayerFour ) ]
    , bidPassed = Dict.fromList [ ( "PlayerOne", True ), ( "PlayerThree", True ), ( "PlayerFour", True ) ]
    , tricks = [ Dict.fromList [ ( "PlayerOne", FaceCard Hearts Ace ), ( "PlayerTwo", FaceCard Hearts King ) ] ]
    , previousRounds =
        [ ( ( PlayerOne, 25 )
          , [ ( "PlayerOne", 20 ), ( "PlayerTwo", 5 ), ( "PlayerThree", 7 ), ( "PlayerFour", 0 ) ]
          )
        ]
    , summary = { teamScores = ( 27, 5 ), winner = Nothing, trick = Nothing, finishedRound = Nothing }
    }


trickTakenState : GameState
trickTakenState =
    { newGameState
        | playerInControl = PlayerTwo
        , trump = Just Spades
        , currentBid = Just ( PlayerTwo, 30 )
        , tricks =
            [ Dict.fromList
                [ ( "PlayerOne", FaceCard Hearts Ace )
                , ( "PlayerTwo", FaceCard Spades King )
                , ( "PlayerThree", FaceCard Hearts Two )
                , ( "PlayerFour", Joker )
                ]
            ]
        , summary =
            { teamScores = ( 0, 0 )
            , winner = Nothing
            , trick = Just { takenBy = PlayerTwo, trickPoints = 40 }
            , finishedRound = Nothing
            }
    }


expectedRequests : List ( String, Request )
expectedRequests =
    [ ( "resume", ResumeRequest { token = "secret-1", tabId = "tab-1", reconnect = True } )
    , ( "createRoom", CreateRoomRequest )
    , ( "joinRoom", JoinRoomRequest "abcd" )
    , ( "setPlayerName", SetPlayerNameRequest "Ada" )
    , ( "initRoom", InitRoomRequest "abcd" )
    , ( "leaveRoom", LeaveRoomRequest "abcd" )
    , ( "swapSeats", SwapSeatsRequest { roomCode = "abcd", seat = 2, otherSeat = 3 } )
    , ( "deal", GameActionRequest Deal )
    , ( "bidPass", GameActionRequest BidPass )
    , ( "bid", GameActionRequest (Bid 25) )
    , ( "playFaceCard", GameActionRequest (Play (FaceCard Diamonds Ace)) )
    , ( "playJoker", GameActionRequest (Play Joker) )
    , ( "pickTrumpHearts", GameActionRequest (PickTrump Hearts) )
    , ( "pickTrumpDiamonds", GameActionRequest (PickTrump Diamonds) )
    , ( "pickTrumpClubs", GameActionRequest (PickTrump Clubs) )
    , ( "pickTrumpSpades", GameActionRequest (PickTrump Spades) )
    , ( "discard", GameActionRequest (Discard (Joker :: List.map (FaceCard Hearts) Face.faces)) )
    , ( "passCards", GameActionRequest (PassCards [ FaceCard Clubs King, Joker ]) )
    , ( "confirm", GameActionRequest Confirm )
    ]
