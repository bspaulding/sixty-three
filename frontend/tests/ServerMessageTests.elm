module ServerMessageTests exposing (all)

{-| What each message from the server does to the model.
-}

import Dict
import Expect
import Fixtures exposing (gameState, inRoom, names, render)
import GamePlayer exposing (GamePlayer(..))
import Json.Encode as E
import Main exposing (Model, Msg(..), Outgoing(..), defaultInitState, step)
import Session exposing (Status(..))
import Set
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WSMessage exposing (Request(..))


tagged : String -> E.Value -> E.Value
tagged type_ payload =
    E.object [ ( "type", E.string type_ ), ( "payload", payload ) ]


typed : String -> List ( String, E.Value ) -> E.Value
typed type_ fields =
    E.object (( "type", E.string type_ ) :: fields)


step_ : E.Value -> Model -> ( Model, List Outgoing )
step_ message =
    step (WebsocketEventReceived (E.encode 0 message))


receive : E.Value -> Model -> Model
receive message =
    step_ message >> Tuple.first


failed : Model
failed =
    { defaultInitState | lastErrorMsg = Just "Nope" }


playerNames : Model -> List ( String, String )
playerNames =
    .playersById >> Dict.toList >> List.map (\( connId, player ) -> ( connId, player.name ))


error : E.Value
error =
    tagged "ErrorResponse" (E.string "You cannot do that")


joined : E.Value
joined =
    typed "JoinedRoom"
        [ ( "roomId", E.string "wxyz" )
        , ( "playerNamesById", E.object [ ( "a", E.string "Ada" ), ( "b", E.string "Grace" ) ] )
        , ( "departed", E.list identity [] )
        ]


{-| A new game as the server sends it.
-}
newGame : E.Value
newGame =
    tagged "State" <|
        E.object
            [ ( "playerInControl", E.string "PlayerThree" )
            , ( "hands", E.list identity [] )
            , ( "handSizes", E.list identity [] )
            , ( "cardsInPlay", E.list identity [] )
            , ( "trump", E.null )
            , ( "currentBid", E.null )
            , ( "playersByConnId", E.object [] )
            , ( "bidPassed", E.list identity [] )
            , ( "tricks", E.list identity [] )
            , ( "previousRounds", E.list identity [] )
            , ( "summary"
              , E.object
                    [ ( "teamScores", E.list E.int [ 0, 0 ] )
                    , ( "winner", E.null )
                    , ( "trick", E.null )
                    , ( "finishedRound", E.null )
                    ]
              )
            ]


newPage : Maybe String -> Model
newPage stored =
    { defaultInitState | session = Session.init { token = stored, tabId = "tab-1" } }


greeting : E.Value
greeting =
    tagged "SessionToken" (E.string "fresh")


resumed : E.Value
resumed =
    tagged "Resumed" <|
        E.object
            [ ( "connId", E.string "one" )
            , ( "roomId", E.null )
            , ( "playerNamesById", E.object [] )
            , ( "state", E.null )
            , ( "departed", E.list identity [] )
            , ( "seats", E.list identity [] )
            ]


connection : Test
connection =
    describe "who one is"
        [ test "takes the connection id" <|
            \_ ->
                receive (tagged "IdentifyConnection" (E.string "c9")) defaultInitState
                    |> .connId
                    |> Expect.equal (Just "c9")
        , test "keeps the made up connection id when debugging" <|
            \_ ->
                { defaultInitState | debugMode = True, connId = Just "debug" }
                    |> receive (tagged "IdentifyConnection" (E.string "c9"))
                    |> .connId
                    |> Expect.equal (Just "debug")
        ]


rooms : Test
rooms =
    describe "rooms and names"
        [ test "enters a created room and drops the old error" <|
            \_ ->
                receive (typed "CreateRoomResponse" [ ( "roomId", E.string "wxyz" ) ]) failed
                    |> Expect.all
                        [ .roomId >> Expect.equal (Just "wxyz")
                        , .lastErrorMsg >> Expect.equal Nothing
                        ]
        , test "enters a joined room, learns who is there and drops the old error" <|
            \_ ->
                receive joined failed
                    |> Expect.all
                        [ .roomId >> Expect.equal (Just "wxyz")
                        , playerNames >> Expect.equal [ ( "a", "Ada" ), ( "b", "Grace" ) ]
                        , .lastErrorMsg >> Expect.equal Nothing
                        ]
        , test "adds a player who joins" <|
            \_ ->
                { defaultInitState | playersById = names [ ( "a", "Ada" ) ] }
                    |> receive (typed "PlayerJoinedRoom" [ ( "connId", E.string "b" ), ( "name", E.string "Grace" ) ])
                    |> playerNames
                    |> Expect.equal [ ( "a", "Ada" ), ( "b", "Grace" ) ]
        , test "renames a player" <|
            \_ ->
                { defaultInitState | playersById = names [ ( "a", "Ada" ) ] }
                    |> receive (typed "PlayerNameChanged" [ ( "connId", E.string "a" ), ( "name", E.string "Countess" ) ])
                    |> playerNames
                    |> Expect.equal [ ( "a", "Countess" ) ]
        ]


game : Test
game =
    describe "game and errors"
        [ test "replaces the game state and drops the old error" <|
            \_ ->
                { failed | gameState = Just gameState }
                    |> receive newGame
                    |> Expect.all
                        [ .gameState >> Maybe.map .playerInControl >> Expect.equal (Just PlayerThree)
                        , .lastErrorMsg >> Expect.equal Nothing
                        ]
        , test "shows what the server refused" <|
            \_ ->
                receive error (inRoom Nothing)
                    |> render
                    |> Query.find [ Selector.class "error" ]
                    |> Query.has [ Selector.text "You cannot do that" ]
        , test "shows each message it cannot read, keeping the model otherwise" <|
            \_ ->
                inRoom Nothing
                    |> receive (tagged "Mystery" E.null)
                    |> receive (tagged "ErrorResponse" (E.int 1))
                    |> Expect.all
                        [ .decodingErrors >> List.length >> Expect.equal 2
                        , .roomId >> Expect.equal (Just "abcd")
                        , render >> Query.findAll [ Selector.tag "pre" ] >> Query.count (Expect.equal 2)
                        , render >> Query.has [ Selector.text "Unknown message type 'Mystery'" ]
                        ]
        ]


sessions : Test
sessions =
    describe "session"
        [ test "a new browser stores the token it is given" <|
            \_ ->
                step_ greeting (newPage Nothing)
                    |> Tuple.second
                    |> Expect.equal [ SaveToken "fresh" ]
        , test "a browser with a token asks to resume" <|
            \_ ->
                step_ greeting (newPage (Just "old"))
                    |> Tuple.second
                    |> Expect.equal [ Request (ResumeRequest { token = "old", tabId = "tab-1", reconnect = False }) ]
        , test "stores the fresh token when the old one is rejected" <|
            \_ ->
                newPage (Just "old")
                    |> receive greeting
                    |> step_ (typed "ResumeRejected" [])
                    |> Tuple.second
                    |> Expect.equal [ SaveToken "fresh" ]
        , test "closes the socket when another tab takes over" <|
            \_ ->
                step_ (typed "SessionTakenOver" []) (inRoom Nothing)
                    |> Expect.all
                        [ Tuple.second >> Expect.equal [ CloseSocket ]
                        , Tuple.first >> .session >> .status >> Expect.equal TakenOver
                        ]
        , test "forgets selected cards and errors on resuming" <|
            \_ ->
                { failed | selectedCards = Set.singleton "Joker" }
                    |> receive resumed
                    |> Expect.all
                        [ .selectedCards >> Expect.equal Set.empty
                        , .lastErrorMsg >> Expect.equal Nothing
                        ]
        ]


all : Test
all =
    describe "server messages" [ connection, rooms, game, sessions ]
