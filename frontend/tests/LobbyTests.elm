module LobbyTests exposing (all)

{-| The four seats shown before a game, and swapping two of them.
-}

import Expect
import Fixtures exposing (byId, click, gameState, inRoom, render)
import Json.Encode as E
import Main exposing (Model, Msg(..), Outgoing(..), step)
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WSMessage exposing (Request(..), Seat(..))


lobby : Model
lobby =
    let
        room =
            inRoom Nothing
    in
    { room | seats = [ PersonSeat "two", PersonSeat "one", FreeSeat, PersonSeat "three" ] }


apply : List Msg -> Model -> Model
apply msgs model =
    List.foldl (\msg -> step msg >> Tuple.first) model msgs


receive : List ( String, E.Value ) -> Model -> Model
receive fields =
    step (WebsocketEventReceived (E.encode 0 (E.object fields))) >> Tuple.first


person : String -> E.Value
person connId =
    E.object [ ( "type", E.string "Person" ), ( "connId", E.string connId ) ]


free : E.Value
free =
    E.object [ ( "type", E.string "Free" ) ]


seatsChanged : List E.Value -> Model -> Model
seatsChanged taken =
    receive [ ( "type", E.string "SeatsChanged" ), ( "seats", E.list identity taken ) ]


seatShows : Int -> List String -> Model -> Expect.Expectation
seatShows number words =
    render
        >> Query.find [ byId ("seat-" ++ String.fromInt number) ]
        >> Query.has (List.map Selector.text words)


seatLacks : Int -> String -> Model -> Expect.Expectation
seatLacks number words =
    render
        >> Query.find [ byId ("seat-" ++ String.fromInt number) ]
        >> Query.hasNot [ Selector.text words ]


shows : String -> Model -> Expect.Expectation
shows words =
    render >> Query.has [ Selector.text words ]


seats : Test
seats =
    describe "the seats"
        [ test "are four, in order, with who is in each" <|
            \_ ->
                Expect.all
                    [ seatShows 1 [ "Seat 1", "Grace" ]
                    , seatShows 2 [ "Seat 2", "Ada" ]
                    , seatShows 3 [ "Seat 3", "Free" ]
                    , seatShows 4 [ "Seat 4", "Edsger" ]
                    , render >> Query.findAll [ Selector.class "seat" ] >> Query.count (Expect.equal 4)
                    ]
                    lobby
        , test "mark the player's own, and no other" <|
            \_ ->
                Expect.all
                    [ seatShows 2 [ "(you)" ], seatLacks 1 "(you)", seatLacks 3 "(you)", seatLacks 4 "(you)" ]
                    lobby
        , test "show which seats are partners" <|
            \_ ->
                Expect.all
                    [ seatShows 1 [ "Team 1 & 3" ]
                    , seatShows 2 [ "Team 2 & 4" ]
                    , seatShows 3 [ "Team 1 & 3" ]
                    , seatShows 4 [ "Team 2 & 4" ]
                    , shows "Seats 1 and 3 play against seats 2 and 4."
                    ]
                    lobby
        , test "follow what the server says" <|
            \_ ->
                lobby
                    |> seatsChanged [ person "one", person "two", free, free ]
                    |> Expect.all [ seatShows 1 [ "Ada" ], seatShows 2 [ "Grace" ], seatShows 4 [ "Free" ] ]
        , test "are shown again after rejoining" <|
            \_ ->
                lobby
                    |> receive
                        [ ( "type", E.string "Resumed" )
                        , ( "payload"
                          , E.object
                                [ ( "connId", E.string "one" )
                                , ( "roomId", E.string "abcd" )
                                , ( "playerNamesById", E.object [ ( "one", E.string "Ada" ) ] )
                                , ( "state", E.null )
                                , ( "departed", E.list identity [] )
                                , ( "seats", E.list identity [ free, free, person "one", free ] )
                                ]
                          )
                        ]
                    |> seatShows 3 [ "Ada", "(you)" ]
        , test "tell someone without one that they are watching" <|
            \_ ->
                { lobby | seats = [ PersonSeat "two", PersonSeat "four", PersonSeat "three", PersonSeat "five" ] }
                    |> shows "All the seats are taken, so you are watching."
        , test "do not tell a seated player that" <|
            \_ ->
                lobby
                    |> render
                    |> Query.hasNot [ Selector.text "All the seats are taken, so you are watching." ]
        , test "are not shown once the game has started" <|
            \_ ->
                { lobby | gameState = Just gameState }
                    |> render
                    |> Query.findAll [ Selector.class "seat" ]
                    |> Query.count (Expect.equal 0)
        ]


chosen : Model
chosen =
    apply [ SeatClicked 2 ] lobby


swapping : Test
swapping =
    describe "swapping"
        [ test "starts by tapping a seat, which sends nothing" <|
            \_ ->
                Expect.all
                    [ click "seat-2" (SeatClicked 2)
                    , step (SeatClicked 2) >> Tuple.second >> Expect.equal []
                    , shows "Tap two seats to swap them."
                    ]
                    lobby
        , test "marks the tapped seat" <|
            \_ ->
                Expect.all
                    [ render >> Query.find [ byId "seat-2" ] >> Query.has [ Selector.class "selected" ]
                    , render >> Query.find [ byId "seat-1" ] >> Query.hasNot [ Selector.class "selected" ]
                    , shows "Tap another seat to swap it with seat 2."
                    ]
                    chosen
        , test "asks the server on tapping a second" <|
            \_ ->
                step (SeatClicked 3) chosen
                    |> Expect.all
                        [ Tuple.second
                            >> Expect.equal [ Request (SwapSeatsRequest { roomCode = "abcd", seat = 2, otherSeat = 3 }) ]
                        , Tuple.first >> .selectedSeat >> Expect.equal Nothing

                        -- The seats move only when the server says so.
                        , Tuple.first >> .seats >> Expect.equal lobby.seats
                        ]
        , test "is called off by tapping the same seat again" <|
            \_ ->
                step (SeatClicked 2) chosen
                    |> Expect.all
                        [ Tuple.second >> Expect.equal []
                        , Tuple.first >> .selectedSeat >> Expect.equal Nothing
                        ]
        , test "is called off when the seats change, so as not to move the wrong person" <|
            \_ ->
                chosen
                    |> seatsChanged [ person "one", person "two", free, free ]
                    |> .selectedSeat
                    |> Expect.equal Nothing
        ]


all : Test
all =
    describe "lobby" [ seats, swapping ]
