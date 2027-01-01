module LeaveTests exposing (all)

{-| Giving up a seat: asking to, being told someone did, and having done it.
-}

import Dict
import Expect
import Fixtures exposing (byId, click, gameState, inRoom, render, summary)
import GameAction exposing (GameAction(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Json.Encode as E
import Main exposing (Model, Msg(..), Outgoing(..), defaultInitState, step)
import Modal exposing (Modal(..))
import Session
import Set
import Team exposing (Team(..))
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WSMessage exposing (Request(..))


apply : List Msg -> Model -> Model
apply msgs model =
    List.foldl (\msg -> step msg >> Tuple.first) model msgs


receive : List ( String, E.Value ) -> Model -> Model
receive fields =
    step (WebsocketEventReceived (E.encode 0 (E.object fields))) >> Tuple.first


departure : ( String, String ) -> E.Value
departure ( connId, name ) =
    E.object [ ( "connId", E.string connId ), ( "name", E.string name ) ]


playerLeft : String -> List ( String, String ) -> Model -> Model
playerLeft connId gone =
    receive
        [ ( "type", E.string "PlayerLeftRoom" )
        , ( "connId", E.string connId )
        , ( "departed", E.list departure gone )
        ]


leftRoom : Model -> Model
leftRoom =
    receive [ ( "type", E.string "LeftRoom" ) ]


shows : String -> Model -> Expect.Expectation
shows words =
    render >> Query.has [ Selector.text words ]


count : Int -> String -> Model -> Expect.Expectation
count n elementId =
    render >> Query.findAll [ byId elementId ] >> Query.count (Expect.equal n)


playing : Model
playing =
    inRoom (Just gameState)


asking : Model
asking =
    apply [ ToggleModal LeaveGameModal ] playing


oneAgainstCpus : GameState
oneAgainstCpus =
    { gameState
        | playersByConnId =
            Dict.fromList [ ( "one", PlayerOne ), ( "cpu-2", PlayerTwo ), ( "cpu-3", PlayerThree ), ( "cpu-4", PlayerFour ) ]
    }


asked : Test
asked =
    describe "leaving"
        [ describe "is offered wherever the player is in a room"
            (List.map
                (\( name, model ) ->
                    test name <|
                        \_ -> click "leave-game" (ToggleModal LeaveGameModal) model
                )
                [ ( "before the game", inRoom Nothing )
                , ( "during it", playing )
                , ( "without a seat", { playing | connId = Just "five" } )
                , ( "once it is over"
                  , inRoom (Just { gameState | summary = { summary | winner = Just TeamOneThree } })
                  )
                ]
            )
        , test "is not offered outside a room" <|
            \_ -> count 0 "leave-game" { defaultInitState | connId = Just "one" }
        , test "is confirmed before anything is sent" <|
            \_ ->
                Expect.all
                    [ count 0 "confirm-leave"
                    , \_ -> step (ToggleModal LeaveGameModal) playing |> Tuple.second |> Expect.equal []
                    , \_ -> click "confirm-leave" LeaveRoom asking
                    , \_ -> click "cancel-leave" (ToggleModal LeaveGameModal) asking
                    ]
                    playing
        , test "warns a seated player that a CPU will take over" <|
            \_ -> shows "A CPU will take your seat." asking
        , test "does not warn of that before the game" <|
            \_ ->
                apply [ ToggleModal LeaveGameModal ] (inRoom Nothing)
                    |> render
                    |> Query.hasNot [ Selector.text "A CPU will take your seat." ]
        , test "warns the only person that the game will end" <|
            \_ ->
                { asking
                    | playersById = Fixtures.names [ ( "one", "Ada" ) ]
                    , gameState = Just oneAgainstCpus
                }
                    |> Expect.all
                        [ shows "This game will end."
                        , render >> Query.hasNot [ Selector.text "A CPU will take your seat." ]
                        ]
        , test "warns them the same when others are only watching" <|
            \_ ->
                { asking
                    | playersById = Fixtures.names [ ( "one", "Ada" ), ( "five", "Joan" ) ]
                    , gameState = Just oneAgainstCpus
                }
                    |> Expect.all
                        [ shows "This game will end."
                        , render >> Query.hasNot [ Selector.text "A CPU will take your seat." ]
                        ]
        , test "sends the room to leave, and closes the question" <|
            \_ ->
                step LeaveRoom asking
                    |> Expect.all
                        [ Tuple.second >> Expect.equal [ Request (LeaveRoomRequest "abcd") ]
                        , Tuple.first >> count 0 "confirm-leave"
                        ]
        , test "goes back to the game on cancelling" <|
            \_ ->
                apply [ ToggleModal LeaveGameModal ] asking
                    |> Expect.all [ count 0 "confirm-leave", count 1 "submit-bid" ]
        ]


left : Model
left =
    { playing
        | tempBid = Just 30
        , tempRoomId = "abcd"
        , selectedCards = Set.singleton "Joker"
        , lastErrorMsg = Just "Nope"
    }
        |> leftRoom


afterLeaving : Test
afterLeaving =
    describe "once out of the room"
        [ test "offers to create or join a room" <|
            \_ ->
                Expect.all
                    [ count 1 "create-room"
                    , count 1 "join-room"
                    , count 0 "leave-game"
                    , count 0 "player-name"
                    ]
                    left
        , test "keeps the player's name and connection, and nothing of the room" <|
            \_ ->
                left
                    |> Expect.all
                        [ .connId >> Expect.equal (Just "one")
                        , .playersById >> Dict.values >> List.map .name >> Expect.equal [ "Ada" ]
                        , .roomId >> Expect.equal Nothing
                        , .gameState >> Expect.equal Nothing
                        , .departed >> Expect.equal []
                        , .tempBid >> Expect.equal Nothing
                        , .tempRoomId >> Expect.equal ""
                        , .selectedCards >> Set.toList >> Expect.equal []
                        , .lastErrorMsg >> Expect.equal Nothing
                        ]
        ]


{-| The game as the server sends it once Grace's seat is the CPU's.
-}
taken : GameState
taken =
    { gameState
        | playersByConnId =
            Dict.fromList [ ( "one", PlayerOne ), ( "cpu-2", PlayerTwo ), ( "three", PlayerThree ), ( "four", PlayerFour ) ]
    }


{-| The game once nobody with a seat is left in it.
-}
abandoned : GameState
abandoned =
    { gameState
        | playersByConnId =
            Dict.fromList [ ( "cpu-1", PlayerOne ), ( "cpu-2", PlayerTwo ), ( "cpu-3", PlayerThree ), ( "cpu-4", PlayerFour ) ]
    }


graceGone : Model
graceGone =
    let
        after =
            playerLeft "two" [ ( "two", "Grace" ) ] playing
    in
    { after | gameState = Just taken }


graceNotice : String
graceNotice =
    "Grace left the game. A CPU is playing their seat."


hasNotice : Int -> Model -> Expect.Expectation
hasNotice n =
    render >> Query.findAll [ Selector.class "departed" ] >> Query.count (Expect.equal n)


othersLeaving : Test
othersLeaving =
    describe "when someone else leaves"
        [ test "they are no longer listed before the game" <|
            \_ ->
                playerLeft "two" [] (inRoom Nothing)
                    |> Expect.all
                        [ shows " with Barbara and Edsger"
                        , count 1 "start-game"
                        , hasNotice 0
                        ]
        , test "nothing is said if they had no seat" <|
            \_ ->
                playerLeft "five" [] playing
                    |> Expect.all [ count 1 "submit-bid", hasNotice 0 ]
        , test "says who left a game under way" <|
            \_ -> shows graceNotice graceGone
        , test "names everyone who has" <|
            \_ ->
                graceGone
                    |> playerLeft "three" [ ( "two", "Grace" ), ( "three", "Edsger" ) ]
                    |> shows "Grace and Edsger left the game. CPUs are playing their seats."
        , test "lets the game go on, or be left" <|
            \_ ->
                Expect.all
                    [ count 1 "submit-bid"
                    , count 1 "pass-bid"
                    , count 1 "leave-game"
                    ]
                    graceGone
        , test "names the CPU which has the seat" <|
            \_ ->
                { graceGone | gameState = Just { taken | playerInControl = PlayerTwo } }
                    |> shows "Waiting for a bid from CPU 2"
        , test "still offers the next hand" <|
            \_ ->
                { graceGone
                    | gameState =
                        Just
                            { taken
                                | summary =
                                    { summary
                                        | finishedRound = Just { roundScores = ( 5, 10 ), stillToConfirm = [ PlayerOne, PlayerTwo ] }
                                    }
                            }
                }
                    |> Expect.all [ count 1 "confirm-round", shows "Still to confirm: Ada, CPU 2" ]
        , test "is still shown after rejoining" <|
            \_ ->
                receive
                    [ ( "type", E.string "Resumed" )
                    , ( "payload"
                      , E.object
                            [ ( "connId", E.string "one" )
                            , ( "roomId", E.string "abcd" )
                            , ( "playerNamesById", E.object [ ( "one", E.string "Ada" ) ] )
                            , ( "state", E.null )
                            , ( "departed", E.list departure [ ( "two", "Grace" ) ] )
                            , ( "seats", E.list identity [] )
                            ]
                      )
                    ]
                    defaultInitState
                    |> shows graceNotice
        , test "is forgotten on joining another room" <|
            \_ ->
                graceGone
                    |> leftRoom
                    |> receive
                        [ ( "type", E.string "JoinedRoom" )
                        , ( "roomId", E.string "wxyz" )
                        , ( "playerNamesById", E.object [ ( "one", E.string "Ada" ) ] )
                        , ( "departed", E.list departure [] )
                        ]
                    |> Expect.all [ count 1 "start-game", hasNotice 0 ]
        , test "is told to someone who joins afterwards" <|
            \_ ->
                receive
                    [ ( "type", E.string "JoinedRoom" )
                    , ( "roomId", E.string "abcd" )
                    , ( "playerNamesById", E.object [ ( "five", E.string "Joan" ) ] )
                    , ( "departed", E.list departure [ ( "two", "Grace" ) ] )
                    ]
                    { defaultInitState | connId = Just "five" }
                    |> shows graceNotice
        , test "claims no CPU play once only watchers are left" <|
            \_ ->
                { graceGone | connId = Just "five", gameState = Just abandoned }
                    |> Expect.all
                        [ shows "Grace left the game. Nobody is playing it now, so it has stopped."
                        , render >> Query.hasNot [ Selector.text "A CPU is playing their seat." ]
                        ]
        ]


all : Test
all =
    describe "leaving a room" [ asked, afterLeaving, othersLeaving ]
