module Presence exposing (badge, roster)

{-| Who has lost their connection. The server says who that is, and it only
does so once a drop has lasted, so what it says is shown as it stands.
-}

import Html exposing (Html, div, li, p, span, text, ul)
import Html.Attributes exposing (class, classList, id)
import WSMessage exposing (ConnId)


{-| Whether one person is connected.
-}
badge : List ConnId -> ConnId -> Html msg
badge disconnected connId =
    let
        gone =
            List.member connId disconnected
    in
    span [ class "presence", classList [ ( "presence-gone", gone ) ] ]
        [ text
            (if gone then
                "disconnected"

             else
                "connected"
            )
        ]


{-| The other people playing a game, and whether it is waiting for one of them.
Once it is won there is nothing left to wait with.
-}
roster :
    { players : List ( ConnId, String )
    , disconnected : List ConnId
    , won : Bool
    }
    -> Html msg
roster { players, disconnected, won } =
    let
        person ( connId, name ) =
            li [ id ("presence-" ++ connId) ]
                [ text (name ++ " "), badge disconnected connId ]
    in
    if List.isEmpty players then
        text ""

    else
        div []
            [ ul [ class "roster" ] (List.map person players)
            , if not won && List.any (\( connId, _ ) -> List.member connId disconnected) players then
                p [ class "presence-waiting" ] [ text "The game waits for anyone disconnected." ]

              else
                text ""
            ]
