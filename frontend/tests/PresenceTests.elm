module PresenceTests exposing (all)

{-| Showing who is connected, before a game and during one.
-}

import Dict
import Expect
import Fixtures exposing (byId, gameState, inRoom, render)
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Json.Encode as E
import Main exposing (Model, Msg(..), step)
import Team exposing (Team(..))
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WSMessage exposing (Seat(..))


receive : List ( String, E.Value ) -> Model -> Model
receive fields =
    step (WebsocketEventReceived (E.encode 0 (E.object fields))) >> Tuple.first


disconnected : List String -> Model -> Model
disconnected connIds =
    receive [ ( "type", E.string "ConnectionsChanged" ), ( "disconnected", E.list E.string connIds ) ]


lobby : Model
lobby =
    let
        room =
            inRoom Nothing
    in
    { room | seats = [ PersonSeat "two", PersonSeat "one", CpuSeat, PersonSeat "three" ] }


againstOneCpu : GameState
againstOneCpu =
    { gameState
        | playersByConnId =
            Dict.fromList [ ( "one", PlayerOne ), ( "two", PlayerTwo ), ( "three", PlayerThree ), ( "cpu-4", PlayerFour ) ]
    }


playing : Model
playing =
    inRoom (Just againstOneCpu)


won : Model
won =
    let
        summary =
            againstOneCpu.summary
    in
    inRoom (Just { againstOneCpu | summary = { summary | winner = Just TeamOneThree } })


{-| A fifth in the room, who has no seat in the game.
-}
watching : Model
watching =
    { playing | connId = Just "five" }


within : String -> List String -> Model -> Expect.Expectation
within elementId words =
    render >> Query.find [ byId elementId ] >> Query.has (List.map Selector.text words)


count : Int -> List Selector.Selector -> Model -> Expect.Expectation
count n selectors =
    render >> Query.findAll selectors >> Query.count (Expect.equal n)


statuses : Int -> Model -> Expect.Expectation
statuses n =
    count n [ Selector.class "presence" ]


waits : Int -> Model -> Expect.Expectation
waits n =
    count n [ Selector.class "presence-waiting" ]


all : Test
all =
    describe "who is connected"
        [ describe "in the lobby"
            [ test "is shown for each other person's seat, and no CPU's or one's own" <|
                \_ ->
                    Expect.all
                        [ within "seat-1" [ "connected" ]
                        , within "seat-4" [ "connected" ]
                        , statuses 2
                        ]
                        lobby
            , test "shows a dropped player as disconnected" <|
                \_ ->
                    disconnected [ "two" ] lobby
                        |> Expect.all
                            [ within "seat-1" [ "disconnected" ]
                            , within "seat-4" [ "connected" ]
                            ]
            , test "shows them connected once they are back" <|
                \_ ->
                    lobby |> disconnected [ "two" ] |> disconnected [] |> within "seat-1" [ "connected" ]
            ]
        , describe "during a game"
            [ test "is shown for the other people playing" <|
                \_ ->
                    Expect.all
                        [ within "presence-two" [ "Grace", "connected" ]
                        , within "presence-three" [ "Edsger", "connected" ]
                        , statuses 2
                        , waits 0
                        ]
                        playing
            , test "shows a dropped player, and that the game waits" <|
                \_ ->
                    disconnected [ "two" ] playing
                        |> Expect.all
                            [ within "presence-two" [ "Grace", "disconnected" ]
                            , within "presence-three" [ "connected" ]
                            , waits 1
                            ]
            , test "does not wait once the game is won" <|
                \_ ->
                    disconnected [ "two" ] won
                        |> Expect.all
                            [ within "presence-two" [ "disconnected" ]
                            , waits 0
                            ]
            , test "is shown to a watcher, for all who play" <|
                \_ -> statuses 3 watching
            , test "does not wait for a dropped watcher" <|
                \_ -> disconnected [ "five" ] playing |> waits 0
            ]
        , describe "a screen drawn afresh"
            [ test "forgets it on joining a room, until told again" <|
                \_ ->
                    lobby
                        |> disconnected [ "two" ]
                        |> receive
                            [ ( "type", E.string "JoinedRoom" )
                            , ( "roomId", E.string "abcd" )
                            , ( "playerNamesById", E.object [] )
                            , ( "departed", E.list identity [] )
                            ]
                        |> .disconnected
                        |> Expect.equal []
            , test "forgets it on resuming, until told again" <|
                \_ ->
                    lobby
                        |> disconnected [ "two" ]
                        |> receive
                            [ ( "type", E.string "Resumed" )
                            , ( "payload"
                              , E.object
                                    [ ( "connId", E.string "one" )
                                    , ( "roomId", E.string "abcd" )
                                    , ( "playerNamesById", E.object [] )
                                    , ( "state", E.null )
                                    , ( "departed", E.list identity [] )
                                    , ( "seats", E.list identity [] )
                                    ]
                              )
                            ]
                        |> .disconnected
                        |> Expect.equal []
            , test "forgets it on leaving the room" <|
                \_ ->
                    lobby
                        |> disconnected [ "two" ]
                        |> receive [ ( "type", E.string "LeftRoom" ) ]
                        |> .disconnected
                        |> Expect.equal []
            ]
        ]
