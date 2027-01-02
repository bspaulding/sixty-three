port module Main exposing (..)

import Browser
import Card exposing (Card(..), unicard)
import Dict
import Face exposing (Face(..))
import GameAction exposing (GameAction(..))
import GamePlayer exposing (GamePlayer(..))
import GameState
import Hand
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Json.Decode as D
import Lobby
import Maybe
import Modal exposing (Modal(..))
import Presence
import Session exposing (Session, Status(..))
import Set exposing (Set)
import String
import Suit exposing (Suit(..))
import Summary
import Team exposing (Team)
import Tuple
import WSMessage



---- PORTS ----


port receiveMessage : (String -> msg) -> Sub msg


port socketClosed : (() -> msg) -> Sub msg


port storeToken : String -> Cmd msg


{-| Closes the socket without reconnecting.
-}
port disconnect : () -> Cmd msg



---- MODEL ----


type alias Player =
    { id : WSMessage.ConnId
    , name : String
    }


type alias Model =
    { connId : Maybe String
    , playersById : Dict.Dict WSMessage.ConnId Player
    , roomId : Maybe WSMessage.RoomId
    , tempRoomId : String
    , tempName : String
    , gameState : Maybe GameState.GameState
    , lastErrorMsg : Maybe String
    , tempBid : Maybe Int -- what the bid box holds, if it is a number
    , selectedCards : Set String -- CardId really just Card.toString
    , hand : Hand.State
    , decodingErrors : List D.Error
    , debugMode : Bool
    , modals : Dict.Dict String Bool
    , session : Session

    -- Who has given up a seat in this room's game to a CPU.
    , departed : List WSMessage.Departure

    -- Who sits where in this room, and the seat tapped first of two to swap.
    , seats : List WSMessage.Seat
    , selectedSeat : Maybe Int

    -- Who in this room has lost their connection.
    , disconnected : List WSMessage.ConnId
    }


defaultInitState =
    { connId = Nothing
    , playersById = Dict.empty
    , roomId = Nothing
    , tempRoomId = ""
    , tempName = ""
    , gameState = Nothing
    , lastErrorMsg = Nothing
    , tempBid = Nothing
    , selectedCards = Set.empty
    , hand = Hand.init
    , decodingErrors = []
    , debugMode = False
    , modals = Dict.empty
    , session = Session.connected
    , departed = []
    , seats = []
    , selectedSeat = Nothing
    , disconnected = []
    }


midGameInitState : Model
midGameInitState =
    { connId = Just "player-three"
    , modals = Dict.empty
    , playersById =
        Dict.fromList
            [ ( "player-three", { id = "player-three", name = "player-three" } )
            , ( "player-one", { id = "player-one", name = "player-one" } )
            , ( "player-two", { id = "player-two", name = "player-two" } )
            , ( "player-four", { id = "player-four", name = "player-four" } )
            ]
    , roomId = Just "prtc"
    , tempRoomId = ""
    , tempName = ""
    , tempBid = Nothing
    , selectedCards = Set.empty
    , hand = Hand.init
    , decodingErrors = []
    , lastErrorMsg = Nothing
    , gameState =
        Just
            { bidPassed = Dict.fromList [ ( "PlayerOne", True ), ( "PlayerThree", True ), ( "PlayerFour", True ) ]
            , cardsInPlay = Dict.fromList []
            , currentBid = Just ( PlayerFour, 25 )
            , hands =
                Dict.fromList
                    [ ( "PlayerThree", [ FaceCard Hearts Four, FaceCard Hearts Five, FaceCard Diamonds Six, FaceCard Diamonds Seven, FaceCard Spades Two ] )
                    ]
            , handSizes = Dict.fromList [ ( "PlayerFour", 5 ), ( "PlayerOne", 5 ), ( "PlayerThree", 5 ), ( "PlayerTwo", 5 ) ]
            , playerInControl = PlayerFour
            , playersByConnId = Dict.fromList [ ( "player-four", PlayerFour ), ( "player-three", PlayerThree ), ( "player-one", PlayerOne ), ( "player-two", PlayerTwo ) ]
            , trump = Just Diamonds
            , previousRounds = []
            , tricks =
                [ Dict.fromList [ ( "PlayerFour", FaceCard Diamonds Ace ), ( "PlayerThree", FaceCard Diamonds Queen ), ( "PlayerTwo", Joker ), ( "PlayerOne", FaceCard Diamonds Eight ) ]
                ]
            , summary =
                { teamScores = ( 0, 0 )
                , winner = Nothing
                , trick = Just { takenBy = PlayerFour, trickPoints = 16 }
                , finishedRound = Nothing
                }
            }
    , debugMode = True
    , session = Session.connected
    , departed = []
    , seats = []
    , selectedSeat = Nothing
    , disconnected = []
    }


init : Session.Flags -> ( Model, Cmd Msg )
init flags =
    ( --midGameInitState
      { defaultInitState | session = Session.init flags }
    , Cmd.none
    )



---- UPDATE ----


type Msg
    = NoOp
    | WebsocketSend String
    | WebsocketEventReceived String
    | CreateRoom
    | JoinRoom
    | TempRoomIdChanged String
    | TempNameChanged String
    | SubmitName
    | StartGame
    | BidChanged String
    | SubmitBid
    | TakeGameAction GameAction
    | CardSelected Card
    | PlayConfirmed Card
    | CardDismissed
    | HandPageShown Int
    | DiscardSelected
    | PassSelected
    | ToggleModal Modal
    | SocketClosed
    | LeaveRoom
    | SeatClicked Int


{-| Something `update` wants done outside the app. Commands cannot be inspected,
so `step` describes them as data and only `update` performs them.
-}
type Outgoing
    = Request WSMessage.Request
    | RawMessage String
    | SaveToken WSMessage.Token
    | CloseSocket


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    step msg model
        |> Tuple.mapSecond (List.map perform >> Cmd.batch)


perform : Outgoing -> Cmd Msg
perform outgoing =
    case outgoing of
        Request request ->
            WSMessage.sendRequest request

        RawMessage message ->
            WSMessage.sendMessage message

        SaveToken token ->
            storeToken token

        CloseSocket ->
            disconnect ()


step : Msg -> Model -> ( Model, List Outgoing )
step msg model =
    handle msg model
        |> Tuple.mapFirst pruneHand


handle : Msg -> Model -> ( Model, List Outgoing )
handle msg model =
    case msg of
        NoOp ->
            ( model, [] )

        LeaveRoom ->
            case model.roomId of
                Just roomId ->
                    ( { model | modals = Dict.remove (Modal.id LeaveGameModal) model.modals }
                    , [ Request (WSMessage.LeaveRoomRequest roomId) ]
                    )

                Nothing ->
                    ( model, [] )

        SeatClicked number ->
            chooseSeat number model

        SocketClosed ->
            ( { model | session = Session.socketClosed model.session }, [] )

        WebsocketSend socketMsg ->
            ( model, [ RawMessage socketMsg ] )

        WebsocketEventReceived eventDataStr ->
            case D.decodeString WSMessage.socketDecoder eventDataStr of
                Ok decodedMessage ->
                    handleWsMessage model decodedMessage

                Err e ->
                    ( { model | decodingErrors = [ e ] ++ model.decodingErrors }, [] )

        CreateRoom ->
            ( model, [ Request WSMessage.CreateRoomRequest ] )

        JoinRoom ->
            ( model, [ Request (WSMessage.JoinRoomRequest model.tempRoomId) ] )

        TempRoomIdChanged roomId ->
            ( { model | tempRoomId = roomId }, [] )

        TempNameChanged name ->
            ( { model | tempName = name }, [] )

        SubmitName ->
            ( model, [ Request (WSMessage.SetPlayerNameRequest model.tempName) ] )

        StartGame ->
            case model.roomId of
                Just roomId ->
                    ( model, [ Request (WSMessage.InitRoomRequest roomId) ] )

                Nothing ->
                    ( model, [] )

        BidChanged bid ->
            ( { model | tempBid = String.toInt bid }, [] )

        SubmitBid ->
            case model.tempBid of
                Just bid ->
                    ( { model | tempBid = Nothing }, [ sendAction (GameAction.Bid bid) ] )

                Nothing ->
                    ( model, [] )

        TakeGameAction gameAction ->
            -- Whatever is done instead of bidding, a pending bid goes stale.
            ( { model | tempBid = Nothing }, [ sendAction gameAction ] )

        CardSelected card ->
            ( tapCard card model, [] )

        PlayConfirmed card ->
            -- Only the popped card can be played, and only on our turn.
            if handMode model == Hand.Playing && Hand.popped model.hand == Just card then
                ( { model | hand = Hand.putBack model.hand }, [ sendAction (Play card) ] )

            else
                ( model, [] )

        CardDismissed ->
            ( { model | hand = Hand.putBack model.hand }, [] )

        HandPageShown page ->
            ( { model | hand = Hand.showPage page model.hand }, [] )

        DiscardSelected ->
            ( { model | selectedCards = Set.empty }
            , [ sendAction (Discard (getSelectedCards model)) ]
            )

        PassSelected ->
            ( { model | selectedCards = Set.empty }
            , [ sendAction (PassCards (getSelectedCards model)) ]
            )

        ToggleModal m ->
            let
                modalId =
                    Modal.id m
            in
            ( { model
                | modals =
                    if Maybe.withDefault False (Dict.get modalId model.modals) then
                        Dict.remove modalId model.modals

                    else
                        Dict.insert modalId True model.modals
              }
            , []
            )


{-| The first tap picks a seat, and the second says which to swap it with.
Tapping the same one again calls it off.
-}
chooseSeat : Int -> Model -> ( Model, List Outgoing )
chooseSeat number model =
    case ( model.roomId, model.selectedSeat ) of
        ( Just roomId, Just first ) ->
            ( { model | selectedSeat = Nothing }
            , if first == number then
                []

              else
                [ Request (WSMessage.SwapSeatsRequest { roomCode = roomId, seat = first, otherSeat = number }) ]
            )

        _ ->
            ( { model | selectedSeat = Just number }, [] )


sendAction : GameAction -> Outgoing
sendAction =
    WSMessage.GameActionRequest >> Request


weAreTricking : Model -> Bool
weAreTricking model =
    case model.gameState of
        Nothing ->
            False

        Just state ->
            GameState.trumpSelected state && GameState.biddingOver state && GameState.allPlayersDiscarded state


mySeat : Model -> Maybe GamePlayer
mySeat model =
    Maybe.map2 Tuple.pair model.connId model.gameState
        |> Maybe.andThen (\( connId, game ) -> Dict.get connId game.playersByConnId)


myHand : Model -> List Card
myHand model =
    Maybe.map2 Tuple.pair (mySeat model) model.gameState
        |> Maybe.andThen (\( seat, game ) -> Dict.get (GamePlayer.toString seat) game.hands)
        |> Maybe.withDefault []


{-| Whether a card may be played from this screen right now.
-}
isMyPlay : Model -> Bool
isMyPlay model =
    case model.gameState of
        Nothing ->
            False

        Just state ->
            weAreTricking model
                && (mySeat model == Just state.playerInControl)
                && (state.summary.winner == Nothing)
                && (state.summary.finishedRound == Nothing)


handMode : Model -> Hand.Mode
handMode model =
    let
        isShedding state =
            GameState.trumpSelected state && GameState.biddingOver state && not (GameState.allPlayersDiscarded state)
    in
    if isMyPlay model then
        Hand.Playing

    else if Maybe.withDefault False (Maybe.map isShedding model.gameState) then
        Hand.Shedding

    else
        Hand.Watching


tapCard : Card -> Model -> Model
tapCard card model =
    case handMode model of
        Hand.Playing ->
            { model | hand = Hand.tap card model.hand }

        Hand.Shedding ->
            { model | selectedCards = toggle (Card.toString card) model.selectedCards }

        Hand.Watching ->
            model


toggle : comparable -> Set comparable -> Set comparable
toggle item items =
    if Set.member item items then
        Set.remove item items

    else
        Set.insert item items


{-| Keeps the hand's view in step with the game, so that a popped card does not
outlive the turn it was popped in.
-}
pruneHand : Model -> Model
pruneHand model =
    { model | hand = Hand.prune (handMode model) (myHand model) model.hand }


getSelectedCards : Model -> List Card
getSelectedCards model =
    List.filter (cardIsSelected model) (myHand model)


cardAction : Maybe GameState.GameState -> Card -> Cmd msg
cardAction gameState card =
    case gameState of
        Nothing ->
            Cmd.none

        Just game ->
            if GameState.allPlayersDiscarded game then
                WSMessage.sendGameAction (Play card)

            else
                WSMessage.sendGameAction (Discard [ card ])


handleWsMessage : Model -> WSMessage.WSMessage -> ( Model, List Outgoing )
handleWsMessage model wsMsg =
    case wsMsg of
        WSMessage.IdentifyConnection connId ->
            if model.debugMode then
                ( model, [] )

            else
                ( { model | connId = Just connId }, [] )

        WSMessage.PlayerNameChanged connId name ->
            ( { model | playersById = Dict.insert connId (Player connId name) model.playersById }, [] )

        WSMessage.PlayerJoinedRoom connId name ->
            ( { model | playersById = Dict.insert connId (Player connId name) model.playersById }, [] )

        WSMessage.JoinedRoomResponse roomId playerNamesById departed ->
            ( { model | roomId = Just roomId, playersById = playersFromNames playerNamesById, departed = departed, disconnected = [], lastErrorMsg = Nothing }, [] )

        WSMessage.CreateRoomResponse roomId ->
            ( { model | roomId = Just roomId, departed = [], lastErrorMsg = Nothing }, [] )

        WSMessage.State gameState ->
            ( { model | gameState = Just gameState, lastErrorMsg = Nothing }, [] )

        WSMessage.ErrorResponse err ->
            ( { model | lastErrorMsg = Just err }, [] )

        WSMessage.SessionToken token ->
            withSession model (Session.greeted token model.session)

        WSMessage.Resumed snapshot ->
            ( restore snapshot model, [] )

        WSMessage.ResumeRejected ->
            -- Nothing on screen survives, but the socket keeps its new id.
            withSession { defaultInitState | connId = model.connId }
                (Session.rejected model.session)

        WSMessage.PlayerLeftRoom connId departed ->
            ( { model | playersById = Dict.remove connId model.playersById, departed = departed }, [] )

        WSMessage.LeftRoom ->
            ( outOfRoom model, [] )

        WSMessage.SeatsChanged seats ->
            -- A seat already tapped may hold someone else now.
            ( { model | seats = seats, selectedSeat = Nothing }, [] )

        WSMessage.ConnectionsChanged disconnected ->
            ( { model | disconnected = disconnected }, [] )

        WSMessage.SessionTakenOver ->
            withSession model (Session.takenOver model.session)


withSession : Model -> ( Session, List Session.Effect ) -> ( Model, List Outgoing )
withSession model ( session, effects ) =
    ( { model | session = session }, List.map fromSessionEffect effects )


fromSessionEffect : Session.Effect -> Outgoing
fromSessionEffect effect =
    case effect of
        Session.SendResume resume ->
            Request (WSMessage.ResumeRequest resume)

        Session.StoreToken token ->
            SaveToken token

        Session.Disconnect ->
            CloseSocket


restore : WSMessage.Snapshot -> Model -> Model
restore snapshot model =
    { model
        | connId = Just snapshot.connId
        , roomId = snapshot.roomId
        , playersById = playersFromNames snapshot.playerNamesById
        , gameState = snapshot.state
        , departed = snapshot.departed
        , seats = snapshot.seats
        , selectedSeat = Nothing

        -- The server follows with who is disconnected, if anyone is.
        , disconnected = []
        , selectedCards = Set.empty
        , lastErrorMsg = Nothing
        , session = Session.resumed model.session
    }


{-| Nothing of the room survives leaving it. Only who the player is does.
-}
outOfRoom : Model -> Model
outOfRoom model =
    { defaultInitState
        | connId = model.connId
        , playersById = Dict.filter (\connId _ -> Just connId == model.connId) model.playersById
        , decodingErrors = model.decodingErrors
        , debugMode = model.debugMode
        , session = model.session
    }


playersFromNames : Dict.Dict WSMessage.ConnId String -> Dict.Dict WSMessage.ConnId Player
playersFromNames =
    Dict.map Player



---- VIEW ----


{-| The controls are only offered while they would reach the player's seat.
-}
view : Model -> Html Msg
view model =
    case model.session.status of
        Connected ->
            screenView model

        Connecting ->
            statusView "Connecting..."

        Resuming ->
            statusView "Rejoining..."

        Reconnecting ->
            statusView "Connection lost. Reconnecting..."

        TakenOver ->
            statusView "This game was opened in another tab or window. Reload to play here."


statusView : String -> Html msg
statusView message =
    div [ class "connection-status" ] [ text message ]


screenView : Model -> Html Msg
screenView model =
    div
        -- Tapping anywhere else puts a popped card back.
        (class "screen"
            :: (if Hand.popped model.hand == Nothing then
                    []

                else
                    [ onClick CardDismissed ]
               )
        )
        [ case model.lastErrorMsg of
            Nothing ->
                div [] []

            Just err ->
                div [ class "error" ] [ text err ]
        , div [] (List.map (\e -> pre [ class "error" ] [ text (D.errorToString e) ]) model.decodingErrors)
        , case model.roomId of
            Just roomId ->
                roomView roomId model

            Nothing ->
                case Dict.get (Maybe.withDefault "" model.connId) model.playersById of
                    Just player ->
                        createOrJoinRoomView model

                    Nothing ->
                        setNameView model
        ]


cardRanksView : Html Msg
cardRanksView =
    let
        trump =
            Hearts

        -- The off five, the other five of trump's colour, is a trump too.
        cards =
            [ Joker, FaceCard (Suit.oppositeTrump trump) Five ]
                ++ List.map (FaceCard trump) Face.faces

        sortedCards =
            List.sortWith (Card.compare trump) cards |> List.reverse
    in
    div [ class "card-ranks-view" ]
        [ table []
            [ thead [] [ th [] [ text "Card" ], th [] [ text "Points" ] ]
            , tbody [] (List.map (cardRanksViewItem trump) sortedCards)
            ]
        ]


modal : Bool -> msg -> List (Html msg) -> Html msg
modal isVisible onCloseMsg contents =
    if isVisible then
        div [ class "modal" ]
            [ div [ class "modal-backdrop" ] []
            , div [ class "modal-inner" ]
                [ button [ class "reset", class "modal-close", onClick onCloseMsg ] [ text "x" ]
                , div [ class "modal-contents" ] contents
                ]
            ]

    else
        div [] []


cardRanksViewItem : Suit -> Card -> Html Msg
cardRanksViewItem trump card =
    let
        faceStr =
            case card of
                FaceCard suit face ->
                    -- Only the off five is listed from outside the trump suit.
                    if suit == trump then
                        Face.toString face

                    else
                        "Off " ++ Face.toString face

                Joker ->
                    "Joker"
    in
    tr []
        [ td [] [ text faceStr ], td [] [ text <| String.fromInt (Card.score trump card) ] ]


setNameView : Model -> Html Msg
setNameView model =
    div [ class "entry" ]
        [ text "Enter a name:"
        , input [ type_ "text", id "player-name", name "name", value model.tempName, onInput TempNameChanged ] []
        , button [ id "submit-player-name", onClick SubmitName ] [ text "Submit" ]
        ]


createOrJoinRoomView : Model -> Html Msg
createOrJoinRoomView model =
    div [ class "entry" ]
        [ button [ id "create-room", onClick CreateRoom ] [ text "Create A Room" ]
        , input [ type_ "text", name "room-id", placeholder "Enter a Room ID", value model.tempRoomId, onInput TempRoomIdChanged ] []
        , button [ id "join-room", onClick JoinRoom ] [ text "Join Room" ]
        ]


finishedTrickView : Model -> GameState.GameState -> Html msg
finishedTrickView model state =
    case state.summary.trick of
        Just { takenBy, trickPoints } ->
            text (playerName model takenBy ++ " takes the trick for " ++ String.fromInt trickPoints ++ " points.")

        Nothing ->
            text ""


scoreView : GameState.GameState -> Html msg
scoreView state =
    teamScoresTable "scores" "Score" state.summary.teamScores


teamScoresTable : String -> String -> ( Int, Int ) -> Html msg
teamScoresTable tableClass title ( teamOddScore, teamEvenScore ) =
    div [ class tableClass ]
        [ table []
            [ thead []
                [ tr [] [ th [ colspan 2 ] [ text title ] ]
                , tr []
                    [ th [] [ text "Player 1/3" ]
                    , th [] [ text "Player 2/4" ]
                    ]
                ]
            , tbody []
                [ tr []
                    [ td [] [ text (String.fromInt teamOddScore) ]
                    , td [] [ text (String.fromInt teamEvenScore) ]
                    ]
                ]
            ]
        ]


gameView : Model -> GamePlayer -> GameState.GameState -> Html Msg
gameView model player state =
    case ( state.summary.winner, state.summary.finishedRound ) of
        ( Just winner, _ ) ->
            gameOverView model player winner state

        ( Nothing, Just finished ) ->
            roundOverView model player finished state

        ( Nothing, Nothing ) ->
            roundView model player state


gameOverView : Model -> GamePlayer -> Team -> GameState.GameState -> Html Msg
gameOverView model player winner state =
    div []
        [ scoreView state
        , text "Game is Over!"
        , winnerView model winner
        , case state.summary.finishedRound of
            Just finished ->
                div []
                    [ lastTrickView model player finished state
                    , confirmView playAgain model player finished.stillToConfirm
                    ]

            Nothing ->
                text ""
        ]


winnerView : Model -> Team -> Html msg
winnerView model winner =
    let
        ( first, second ) =
            Team.seats winner
    in
    div [ class "winning-team" ]
        [ text (playerName model first ++ " and " ++ playerName model second ++ " win!") ]


{-| Who has given up their seat, if anyone has, and what that means for the
game.
-}
departedView : Model -> Html msg
departedView model =
    let
        consequence one many =
            if Maybe.map (peoplePlaying >> List.isEmpty) model.gameState == Just True then
                "Nobody is playing it now, so it has stopped."

            else if List.length model.departed == 1 then
                one

            else
                many
    in
    if List.isEmpty model.departed then
        text ""

    else
        div [ class "departed" ]
            [ text
                (listed (List.map .name model.departed)
                    ++ " left the game. "
                    ++ consequence "A CPU is playing their seat." "CPUs are playing their seats."
                )
            ]


{-| The connections in the game's seats which are not the computer's.
-}
peoplePlaying : GameState.GameState -> List WSMessage.ConnId
peoplePlaying game =
    Dict.keys game.playersByConnId
        |> List.filter (\connId -> WSMessage.cpuName connId == Nothing)


leaveView : Model -> Html Msg
leaveView model =
    div []
        [ button [ id "leave-game", onClick (ToggleModal LeaveGameModal) ] [ text "Leave game" ]
        , modal (isModalOpen LeaveGameModal model) (ToggleModal LeaveGameModal) [ confirmLeaveView model ]
        ]


confirmLeaveView : Model -> Html Msg
confirmLeaveView model =
    div [ class "confirm-leave" ]
        [ p [] [ text "Leave this game?" ]
        , leaveWarning model
        , button [ id "confirm-leave", onClick LeaveRoom ] [ text "Yes, leave" ]
        , button [ id "cancel-leave", onClick (ToggleModal LeaveGameModal) ] [ text "Stay" ]
        ]


{-| What leaving would do to a game this player has a seat in. A CPU only takes
it if someone else is still playing.
-}
leaveWarning : Model -> Html msg
leaveWarning model =
    case ( mySeat model, model.gameState ) of
        ( Just _, Just game ) ->
            if List.any (\connId -> Just connId /= model.connId) (peoplePlaying game) then
                p [] [ text "A CPU will take your seat." ]

            else
                p [] [ text "This game will end." ]

        _ ->
            text ""


isModalOpen : Modal -> Model -> Bool
isModalOpen which model =
    Maybe.withDefault False (Dict.get (Modal.id which) model.modals)


roundOverView : Model -> GamePlayer -> Summary.FinishedRound -> GameState.GameState -> Html Msg
roundOverView model player finished state =
    div []
        [ scoreView state
        , bidView model state
        , trumpView state
        , lastTrickView model player finished state
        , confirmView nextHand model player finished.stillToConfirm
        ]


{-| How a round ended: who took the last trick, its cards, and the round's score.
-}
lastTrickView : Model -> GamePlayer -> Summary.FinishedRound -> GameState.GameState -> Html Msg
lastTrickView model player finished state =
    div []
        [ div [ class "winning-player" ] [ finishedTrickView model state ]
        , cardsInPlayView player (Maybe.withDefault Dict.empty (List.head state.tricks))
        , roundScoreView finished.roundScores
        ]


roundScoreView : ( Int, Int ) -> Html msg
roundScoreView scores =
    teamScoresTable "round-scores" "This round" scores


{-| The wording for what everyone is being asked to agree to.
-}
type alias ConfirmPrompt =
    { buttonId : String
    , label : String
    , waiting : String
    }


nextHand : ConfirmPrompt
nextHand =
    { buttonId = "confirm-round"
    , label = "Continue to the next hand"
    , waiting = "Waiting for the others to continue."
    }


playAgain : ConfirmPrompt
playAgain =
    { buttonId = "play-again"
    , label = "Play again"
    , waiting = "Waiting for the others to play again."
    }


confirmView : ConfirmPrompt -> Model -> GamePlayer -> List GamePlayer -> Html Msg
confirmView prompt model player stillToConfirm =
    div []
        [ if List.member player stillToConfirm then
            button [ id prompt.buttonId, onClick (TakeGameAction Confirm) ] [ text prompt.label ]

          else
            div [] [ text prompt.waiting ]
        , div [ class "still-to-confirm" ]
            [ text ("Still to confirm: " ++ String.join ", " (List.map (playerName model) stillToConfirm)) ]
        ]


bidView : Model -> GameState.GameState -> Html msg
bidView model state =
    case state.currentBid of
        Nothing ->
            div [] [ text "No one has bid yet." ]

        Just ( bidPlayer, bid ) ->
            div [] [ text <| "The bid belongs to " ++ playerName model bidPlayer ++ " at " ++ String.fromInt bid ]


trumpView : GameState.GameState -> Html msg
trumpView state =
    case state.trump of
        Nothing ->
            text ""

        Just suit ->
            div [] (trumpName suit)


trumpName : Suit -> List (Html msg)
trumpName suit =
    [ text "trump is "
    , span [ id "trump-suit" ] [ text <| Suit.toString suit ]
    ]


roundView : Model -> GamePlayer -> GameState.GameState -> Html Msg
roundView model player state =
    div []
        [ scoreView state
        , bidView model state
        , if GameState.biddingOver state then
            case state.trump of
                Nothing ->
                    if state.playerInControl == player then
                        selectTrumpForm

                    else
                        div [] [ text "ok, bidding is over! waiting on trump to be selected" ]

                Just suit ->
                    div [] <|
                        trumpName suit
                        ++ [ if List.length (Maybe.withDefault [] (Dict.get (GamePlayer.toString player) state.hands)) <= 6 then
                            if GameState.allPlayersDiscarded state then
                                let
                                    cardsInPlay =
                                        if Dict.isEmpty state.cardsInPlay then
                                            Maybe.withDefault Dict.empty (List.head state.tricks)

                                        else
                                            state.cardsInPlay
                                in
                                div []
                                    [ if state.playerInControl == player then
                                        div [] [ text "tap a card, then confirm to play it" ]

                                      else
                                        div [] [ text ("waiting for " ++ playerName model state.playerInControl ++ " to play a card.") ]
                                    , div [ class "winning-player" ] [ finishedTrickView model state ]
                                    , div [ class "table-area" ]
                                        [ cardsInPlayView player cardsInPlay
                                        , button [ class "show-card-values", onClick (ToggleModal CardRanksModal) ] [ text "Show Card Values" ]
                                        ]
                                    , modal (isModalOpen CardRanksModal model) (ToggleModal CardRanksModal) [ cardRanksView ]
                                    ]

                            else
                                div [] [ text "you have discarded! waiting for everyone else..." ]

                          else
                            div [] [ text "select cards to discard or pass" ]
                           ]

          else if state.playerInControl == player then
            bidFormView model.tempBid

          else
            div [] [ text <| "Waiting for a bid from " ++ playerName model state.playerInControl ]
        , Hand.view handHandlers (handMode model) (cardIsSelected model) model.hand (myHand model)
        ]


handHandlers : Hand.Handlers Msg
handHandlers =
    { tapped = CardSelected
    , shownPage = HandPageShown
    , played = PlayConfirmed
    , discard = DiscardSelected
    , pass = PassSelected
    }


cardIsSelected : Model -> Card -> Bool
cardIsSelected model card =
    Set.member (Card.toString card) model.selectedCards


sortCardsByPlayer : ( String, Card ) -> Int
sortCardsByPlayer ( playerStr, _ ) =
    case playerStr of
        "PlayerOne" ->
            1

        "PlayerTwo" ->
            2

        "PlayerThree" ->
            3

        "PlayerFour" ->
            4

        _ ->
            -1


gamePlayers =
    [ PlayerOne, PlayerTwo, PlayerThree, PlayerFour ]


cardsInPlayView : GamePlayer -> Dict.Dict String Card.Card -> Html Msg
cardsInPlayView povPlayer cardByPlayer =
    div [ class "cards-in-play", class (GamePlayer.toString povPlayer) ] <|
        List.indexedMap
            (\i p ->
                div []
                    [ case Dict.get (GamePlayer.toString p) cardByPlayer of
                        Just card ->
                            cardElement [ class "not-selected" ] card

                        Nothing ->
                            cardBackView
                    , div [] [ text (GamePlayer.toString p) ]
                    ]
            )
            gamePlayers


selectTrumpForm : Html Msg
selectTrumpForm =
    div []
        [ text "Congrats, you won the bid!"
        , div [ class "trump-choices" ]
            [ span [] [ text "Please select a trump suit:" ]
            , button [ id "select-trump-hearts", onClick (TakeGameAction (PickTrump Hearts)) ] [ text "Hearts" ]
            , button [ id "select-trump-diamonds", onClick (TakeGameAction (PickTrump Diamonds)) ] [ text "Diamonds" ]
            , button [ id "select-trump-clubs", onClick (TakeGameAction (PickTrump Clubs)) ] [ text "Clubs" ]
            , button [ id "select-trump-spades", onClick (TakeGameAction (PickTrump Spades)) ] [ text "Spades" ]
            ]
        ]



-- TODO: playerName should look up connId for player and name for connId


playerName : Model -> GamePlayer -> String
playerName model player =
    case model.gameState of
        Nothing ->
            "Unknown"

        Just state ->
            playerName_ model.playersById state.playersByConnId player


tupleFlip t =
    ( Tuple.second t, Tuple.first t )


dictFlip d =
    Dict.toList d
        |> List.map tupleFlip
        |> Dict.fromList


playerName_ playersByConnId gamePlayersByConnId player =
    let
        connIdsByGamePlayer =
            dictFlip <| Dict.map (\k v -> GamePlayer.toString v) gamePlayersByConnId

        connId =
            Maybe.withDefault "" <|
                Dict.get (GamePlayer.toString player) connIdsByGamePlayer
    in
    case Dict.get connId playersByConnId of
        Nothing ->
            Maybe.withDefault "Unknown" (WSMessage.cpuName connId)

        Just p ->
            p.name


bidFormView : Maybe Int -> Html Msg
bidFormView tempBid =
    div [ class "bid-form" ]
        [ span [] [ text "Enter Bid: " ]
        , input
            [ type_ "number"
            , id "enter-bid"
            , value (Maybe.withDefault "" (Maybe.map String.fromInt tempBid))
            , onInput BidChanged
            ]
            []
        , button [ id "submit-bid", onClick SubmitBid ] [ text "Submit Bid" ]
        , button [ id "pass-bid", onClick (TakeGameAction GameAction.BidPass) ] [ text "Pass" ]
        ]


cardBackView =
    div [ class "card card-back" ] [ text Card.unicardBack ]


cardElement : List (Attribute msg) -> Card -> Html msg
cardElement attributes card =
    div
        ([ id (Card.domId card)
         , class "card"
         , class (Card.suitClass card)
         ]
            ++ attributes
        )
        [ img [ src (Card.imagePath card) ] [] ]


roomView : WSMessage.RoomId -> Model -> Html Msg
roomView roomId model =
    div []
        [ div [ class "room-header" ]
            [ div [] [ roomDescription roomId model ]
            , leaveView model
            ]
        , departedView model
        , rosterView model
        , seatView model
        ]


{-| Whether the others playing the game under way are connected. The lobby
shows this on its seats instead.
-}
rosterView : Model -> Html msg
rosterView model =
    let
        others =
            Maybe.map peoplePlaying model.gameState
                |> Maybe.withDefault []
                |> List.filter (\connId -> Just connId /= model.connId)
    in
    Presence.roster
        { players =
            List.map (\connId -> ( connId, nameOf model connId )) others
                |> List.sortBy Tuple.second
        , disconnected = model.disconnected
        , won = Maybe.andThen (.summary >> .winner) model.gameState /= Nothing
        }


nameOf : Model -> WSMessage.ConnId -> String
nameOf model connId =
    Dict.get connId model.playersById |> Maybe.map .name |> Maybe.withDefault "Unknown"


{-| What the player can see and do in a room whose game, if any, is going on.
-}
seatView : Model -> Html Msg
seatView model =
    case ( model.connId, model.gameState ) of
        ( Just connId, Just state ) ->
            case Dict.get connId state.playersByConnId of
                Just player ->
                    gameView model player state

                Nothing ->
                    div [] [ text "This game has already started, so there is no seat for you." ]

        _ ->
            lobbyView model


lobbyView : Model -> Html Msg
lobbyView model =
    Lobby.view
        { seats = model.seats
        , selected = model.selectedSeat
        , connId = model.connId
        , nameOf = nameOf model
        , disconnected = model.disconnected
        , onSeat = SeatClicked
        , onStart = StartGame
        }


roomDescription : String -> Model -> Html msg
roomDescription roomId model =
    let
        prefix =
            [ text "In room ", span [ id "room-id" ] [ text <| String.toUpper roomId ] ]

        namesL =
            Dict.remove (Maybe.withDefault "" model.connId) model.playersById
                |> Dict.values
                |> List.map .name
                |> List.sort

        names =
            listed namesL

        suffix =
            if Dict.size model.playersById == 1 then
                ", all alone 😿."

            else
                " with " ++ names
    in
    span [] (prefix ++ [ text suffix ])



{-| Names as a phrase: "a", "a and b" or "a, b, and c".
-}
listed : List String -> String
listed items =
    case List.reverse items of
        last :: second :: [] ->
            second ++ " and " ++ last

        last :: first :: rest ->
            String.join ", " (List.reverse (first :: rest)) ++ ", and " ++ last

        _ ->
            String.concat items



---- SUBSCRIPTIONS ----


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ receiveMessage WebsocketEventReceived
        , socketClosed (\_ -> SocketClosed)
        ]



---- PROGRAM ----


main : Program Session.Flags Model Msg
main =
    Browser.element
        { view = view
        , init = init
        , update = update
        , subscriptions = subscriptions
        }
