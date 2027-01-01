module Lobby exposing (Config, view)

{-| A room before its game: who sits where, and rearranging that.
-}

import Html exposing (Html, button, div, p, span, text)
import Html.Attributes exposing (attribute, class, classList, id)
import Html.Events exposing (onClick)
import Presence
import WSMessage exposing (ConnId, Seat(..))


type alias Config msg =
    { seats : List Seat

    -- The seat tapped first of the two to swap, numbered from one.
    , selected : Maybe Int
    , connId : Maybe ConnId
    , nameOf : ConnId -> String
    , disconnected : List ConnId
    , onSeat : Int -> msg
    , onStart : msg
    }


view : Config msg -> Html msg
view config =
    div [ class "lobby" ]
        [ seatsView config
        , div [] [ button [ id "start-game", onClick config.onStart ] [ text "Start Game" ] ]
        ]


{-| Nothing until the server has said who sits where.
-}
seatsView : Config msg -> Html msg
seatsView config =
    if List.isEmpty config.seats then
        text ""

    else
        div []
            [ p [] [ text "Seats 1 and 3 play against seats 2 and 4." ]
            , p [] [ text (hint config.selected) ]
            , div [ class "seats" ] (List.indexedMap (\index -> seatView config (index + 1)) config.seats)
            , if isSeated config then
                text ""

              else
                p [] [ text "All the seats are taken, so you are watching." ]
            ]


{-| Someone with no seat is only watching once there is no CPU's for them to take.
-}
isSeated : Config msg -> Bool
isSeated config =
    List.any (\seat -> seat == CpuSeat || isOwn config seat) config.seats


isOwn : Config msg -> Seat -> Bool
isOwn config seat =
    Maybe.map PersonSeat config.connId == Just seat


hint : Maybe Int -> String
hint selected =
    case selected of
        Just number ->
            "Tap another seat to swap it with seat " ++ String.fromInt number ++ "."

        Nothing ->
            "Tap two seats to swap them."


{-| Partners sit opposite, so the teams alternate round the table.
-}
teamName : Int -> String
teamName number =
    if modBy 2 number == 1 then
        "Team 1 & 3"

    else
        "Team 2 & 4"


occupantName : Config msg -> Seat -> String
occupantName config seat =
    case seat of
        CpuSeat ->
            "CPU"

        PersonSeat connId ->
            if isOwn config seat then
                config.nameOf connId ++ " (you)"

            else
                config.nameOf connId


{-| Only other people have a connection worth showing.
-}
presenceView : Config msg -> Seat -> Html msg
presenceView config seat =
    case seat of
        PersonSeat connId ->
            if isOwn config seat then
                text ""

            else
                Presence.badge config.disconnected connId

        CpuSeat ->
            text ""


seatView : Config msg -> Int -> Seat -> Html msg
seatView config number seat =
    let
        isSelected =
            config.selected == Just number
    in
    button
        [ id ("seat-" ++ String.fromInt number)
        , class "seat"
        , classList
            [ ( "team-odd", modBy 2 number == 1 )
            , ( "team-even", modBy 2 number == 0 )
            , ( "selected", isSelected )
            ]
        , attribute "aria-pressed"
            (if isSelected then
                "true"

             else
                "false"
            )
        , onClick (config.onSeat number)
        ]
        [ span [] [ text ("Seat " ++ String.fromInt number) ]
        , span []
            [ span [ class "seat-occupant" ] [ text (occupantName config seat) ]
            , presenceView config seat
            ]
        , span [] [ text (teamName number) ]
        ]
