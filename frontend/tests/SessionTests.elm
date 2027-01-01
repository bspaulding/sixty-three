module SessionTests exposing (all)

{-| Taking a seat back after a reload or a dropped connection.
-}

import Dict
import Expect
import GamePlayer exposing (GamePlayer(..))
import Json.Encode as E
import Main exposing (Model, Msg(..), defaultInitState)
import Session exposing (Effect(..), Session, Status(..))
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


newPage : Maybe String -> Session
newPage stored =
    Session.init { token = stored, tabId = "tab-1" }


resumeRequest : Bool -> Effect
resumeRequest reconnect =
    SendResume { token = "old", tabId = "tab-1", reconnect = reconnect }


sessionSteps : Test
sessionSteps =
    describe "Session"
        [ test "keeps the first token a new browser is given" <|
            \_ ->
                newPage Nothing
                    |> Session.greeted "fresh"
                    |> Expect.all
                        [ Tuple.first >> .status >> Expect.equal Connected
                        , Tuple.first >> .stored >> Expect.equal (Just "fresh")
                        , Tuple.second >> Expect.equal [ StoreToken "fresh" ]
                        ]
        , test "a loaded page resumes its stored token without replacing it" <|
            \_ ->
                newPage (Just "old")
                    |> Session.greeted "fresh"
                    |> Expect.all
                        [ Tuple.first >> .status >> Expect.equal Resuming
                        , Tuple.first >> .stored >> Expect.equal (Just "old")
                        , Tuple.second >> Expect.equal [ resumeRequest False ]
                        ]
        , test "a page that held the seat says it is reconnecting" <|
            \_ ->
                newPage (Just "old")
                    |> Session.greeted "fresh"
                    |> Tuple.first
                    |> Session.resumed
                    |> Session.socketClosed
                    |> Session.greeted "newer"
                    |> Tuple.second
                    |> Expect.equal [ resumeRequest True ]
        , test "a page that never got its seat back still counts as newly loaded" <|
            \_ ->
                newPage (Just "old")
                    |> Session.greeted "fresh"
                    |> Tuple.first
                    |> Session.socketClosed
                    |> Session.greeted "newer"
                    |> Tuple.second
                    |> Expect.equal [ resumeRequest False ]
        , test "replaces a rejected token with the fresh one" <|
            \_ ->
                newPage (Just "old")
                    |> Session.greeted "fresh"
                    |> Tuple.first
                    |> Session.rejected
                    |> Expect.all
                        [ Tuple.first >> .status >> Expect.equal Connected
                        , Tuple.first >> .stored >> Expect.equal (Just "fresh")
                        , Tuple.second >> Expect.equal [ StoreToken "fresh" ]
                        ]
        , test "stops for good once the game is opened elsewhere" <|
            \_ ->
                newPage (Just "old")
                    |> Session.takenOver
                    |> Expect.all
                        [ Tuple.second >> Expect.equal [ Disconnect ]
                        , Tuple.first >> Session.socketClosed >> .status >> Expect.equal TakenOver
                        , Tuple.first >> Session.greeted "fresh" >> Tuple.second >> Expect.equal []
                        ]
        ]



-- The screen


receive : E.Value -> Model -> Model
receive message =
    Main.update (WebsocketEventReceived (E.encode 0 message)) >> Tuple.first


tagged : String -> E.Value -> E.Value
tagged type_ payload =
    E.object [ ( "type", E.string type_ ), ( "payload", payload ) ]


reloadedPage : Model
reloadedPage =
    { defaultInitState | session = newPage (Just "old") }
        |> receive (tagged "IdentifyConnection" (E.string "temporary"))
        |> receive (tagged "SessionToken" (E.string "fresh"))


snapshot : E.Value
snapshot =
    tagged "Resumed" <|
        E.object
            [ ( "connId", E.string "conn-1" )
            , ( "roomId", E.string "abcd" )
            , ( "playerNamesById", E.object [ ( "conn-1", E.string "Ada" ), ( "conn-2", E.string "Grace" ) ] )
            , ( "state", E.null )
            , ( "departed", E.list identity [] )
            , ( "seats", E.list identity [] )
            ]


rejection : E.Value
rejection =
    E.object [ ( "type", E.string "ResumeRejected" ) ]


screen : Model -> Query.Single Msg
screen =
    Main.view >> Query.fromHtml


screens : Test
screens =
    describe "screen"
        [ test "offers no controls until the server has answered" <|
            \_ ->
                screen { defaultInitState | session = newPage Nothing }
                    |> Query.hasNot [ Selector.tag "button" ]
        , test "offers no controls while resuming" <|
            \_ ->
                screen reloadedPage
                    |> Query.hasNot [ Selector.tag "button" ]
        , test "restores the room, names and seat" <|
            \_ ->
                receive snapshot reloadedPage
                    |> Expect.all
                        [ .connId >> Expect.equal (Just "conn-1")
                        , .roomId >> Expect.equal (Just "abcd")
                        , .playersById >> Dict.values >> List.map .name >> Expect.equal [ "Ada", "Grace" ]
                        , screen >> Query.has [ Selector.id "start-game" ]
                        , screen >> Query.has [ Selector.text " with Grace" ]
                        ]
        , test "shows the sign-in screen when the token is rejected" <|
            \_ ->
                receive snapshot reloadedPage
                    |> (\model -> { model | session = Session.socketClosed model.session })
                    |> receive (tagged "IdentifyConnection" (E.string "temporary-2"))
                    |> receive (tagged "SessionToken" (E.string "newer"))
                    |> receive rejection
                    |> Expect.all
                        [ .roomId >> Expect.equal Nothing
                        , .connId >> Expect.equal (Just "temporary-2")
                        , screen >> Query.has [ Selector.id "player-name" ]
                        ]
        , test "says the connection was lost" <|
            \_ ->
                receive snapshot reloadedPage
                    |> Main.update SocketClosed
                    |> Tuple.first
                    |> screen
                    |> Query.has [ Selector.text "Connection lost. Reconnecting..." ]
        , test "says the game was opened elsewhere" <|
            \_ ->
                receive snapshot reloadedPage
                    |> receive (E.object [ ( "type", E.string "SessionTakenOver" ) ])
                    |> screen
                    |> Query.has [ Selector.containing [ Selector.text "opened in another tab" ] ]
        ]


all : Test
all =
    describe "rejoining" [ sessionSteps, screens ]
