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
        , test "warns a seated player that the others cannot go on" <|
            \_ -> shows "The others will not be able to go on with this game." asking
        , test "does not warn of that before the game" <|
            \_ ->
                apply [ ToggleModal LeaveGameModal ] (inRoom Nothing)
                    |> render
                    |> Query.hasNot [ Selector.text "The others will not be able to go on with this game." ]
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


frozen : Model
frozen =
    playerLeft "two" [ ( "two", "Grace" ) ] playing


othersLeaving : Test
othersLeaving =
    describe "when someone else leaves"
        [ test "they are no longer listed before the game" <|
            \_ ->
                playerLeft "two" [] (inRoom Nothing)
                    |> Expect.all
                        [ shows " with Barbara and Edsger"
                        , count 1 "start-game"
                        ]
        , test "the game goes on if they had no seat" <|
            \_ ->
                playerLeft "five" [] playing
                    |> count 1 "submit-bid"
        , test "says who left a game under way" <|
            \_ -> shows "Grace left the game, so it cannot continue." frozen
        , test "names everyone who has" <|
            \_ ->
                frozen
                    |> playerLeft "three" [ ( "two", "Grace" ), ( "three", "Edsger" ) ]
                    |> shows "Grace and Edsger left the game, so it cannot continue."
        , test "offers nothing to do but leave" <|
            \_ ->
                Expect.all
                    [ count 0 "submit-bid"
                    , count 0 "pass-bid"
                    , count 0 "start-game"
                    , count 1 "leave-game"
                    ]
                    frozen
        , test "offers no next hand or new game" <|
            \_ ->
                inRoom
                    (Just
                        { gameState
                            | summary =
                                { summary
                                    | winner = Just TeamTwoFour
                                    , finishedRound = Just { roundScores = ( 5, 210 ), stillToConfirm = [ PlayerOne ] }
                                }
                        }
                    )
                    |> playerLeft "two" [ ( "two", "Grace" ) ]
                    |> Expect.all
                        [ count 0 "play-again"
                        , count 0 "confirm-round"

                        -- The result still names the player who has gone.
                        , shows "Grace and Barbara win!"
                        ]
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
                    |> shows "Grace left the game, so it cannot continue."
        , test "is forgotten on joining another room" <|
            \_ ->
                frozen
                    |> leftRoom
                    |> receive
                        [ ( "type", E.string "JoinedRoom" )
                        , ( "roomId", E.string "wxyz" )
                        , ( "playerNamesById", E.object [ ( "one", E.string "Ada" ) ] )
                        ]
                    |> count 1 "start-game"
        ]


all : Test
all =
    describe "leaving a room" [ asked, afterLeaving, othersLeaving ]
