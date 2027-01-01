module UpdateTests exposing (all)

{-| What the player's actions change, and what they send to the server.
-}

import Card exposing (Card(..))
import Dict
import Expect
import Face exposing (Face(..))
import Fixtures exposing (byId, gameState, inRoom, render)
import GameAction exposing (GameAction(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Html.Attributes
import Main exposing (Model, Msg(..), Outgoing(..), defaultInitState, step)
import Modal exposing (Modal(..))
import Session exposing (Status(..))
import Set
import Suit exposing (Suit(..))
import Test exposing (..)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WSMessage exposing (Request(..))


ace : Card
ace =
    FaceCard Hearts Ace


ten : Card
ten =
    FaceCard Spades Ten


apply : List Msg -> Model -> Model
apply msgs model =
    List.foldl (\msg -> step msg >> Tuple.first) model msgs


sent : Msg -> Model -> List Outgoing
sent msg =
    step msg >> Tuple.second


discarding : Model
discarding =
    inRoom (Just { gameState | trump = Just Hearts, currentBid = Just ( PlayerOne, 126 ) })


tricking : Model
tricking =
    inRoom
        (Just
            { gameState
                | trump = Just Hearts
                , currentBid = Just ( PlayerOne, 126 )
                , handSizes = Dict.map (\_ _ -> 6) gameState.handSizes
            }
        )


selected : List Card -> Set.Set String
selected =
    List.map Card.toString >> Set.fromList


{-| What pressing Submit Bid sends, going through the rendered button.
-}
submitBid : Model -> Result String (List Outgoing)
submitBid model =
    render model
        |> Query.find [ byId "submit-bid" ]
        |> Event.simulate Event.click
        |> Event.toResult
        |> Result.map (\msg -> sent msg model)


bids : Test
bids =
    let
        open =
            inRoom (Just gameState)

        typed inputs =
            apply (List.map BidChanged inputs) open

        boxHolds content =
            render >> Query.find [ byId "enter-bid" ] >> Query.has [ Selector.attribute (Html.Attributes.value content) ]
    in
    describe "the bid box"
        [ test "sends the number that was typed" <|
            \_ ->
                typed [ "3", "30" ]
                    |> submitBid
                    |> Expect.equal (Ok [ Request (GameActionRequest (Bid 30)) ])
        , test "sends nothing when nothing was typed" <|
            \_ -> submitBid open |> Expect.equal (Ok [])
        , test "sends nothing once the number is cleared" <|
            \_ -> typed [ "30", "" ] |> submitBid |> Expect.equal (Ok [])
        , test "sends nothing once the number is made invalid" <|
            \_ -> typed [ "30", "3.5" ] |> submitBid |> Expect.equal (Ok [])
        , test "shows the pending bid in the box" <|
            \_ -> typed [ "30" ] |> boxHolds "30"
        , test "empties the box after submitting" <|
            \_ ->
                typed [ "30" ]
                    |> apply [ SubmitBid ]
                    |> Expect.all
                        [ boxHolds ""
                        , submitBid >> Expect.equal (Ok [])
                        ]
        , test "forgets the pending bid on passing" <|
            \_ ->
                typed [ "30" ]
                    |> apply [ TakeGameAction BidPass ]
                    |> boxHolds ""
        ]


lobby : Test
lobby =
    describe "before the game"
        [ test "remembers the name being typed and submits it" <|
            \_ ->
                apply [ TempNameChanged "Ad", TempNameChanged "Ada" ] defaultInitState
                    |> sent SubmitName
                    |> Expect.equal [ Request (SetPlayerNameRequest "Ada") ]
        , test "asks for a new room" <|
            \_ ->
                sent CreateRoom defaultInitState
                    |> Expect.equal [ Request CreateRoomRequest ]
        , test "joins the room that was typed" <|
            \_ ->
                apply [ TempRoomIdChanged "wxyz" ] defaultInitState
                    |> sent JoinRoom
                    |> Expect.equal [ Request (JoinRoomRequest "wxyz") ]
        , test "starts the game of the current room" <|
            \_ ->
                sent StartGame (inRoom Nothing)
                    |> Expect.equal [ Request (InitRoomRequest "abcd") ]
        , test "cannot start a game outside a room" <|
            \_ -> sent StartGame defaultInitState |> Expect.equal []
        , test "sends a raw message as it is" <|
            \_ ->
                sent (WebsocketSend "hello") defaultInitState
                    |> Expect.equal [ RawMessage "hello" ]
        ]


actions : Test
actions =
    describe "game actions"
        [ test "bids the number that was typed" <|
            \_ ->
                apply [ BidChanged "42" ] (inRoom (Just gameState))
                    |> .tempBid
                    |> Expect.equal (Just 42)
        , test "sends the action taken" <|
            \_ ->
                sent (TakeGameAction (PickTrump Clubs)) discarding
                    |> Expect.equal [ Request (GameActionRequest (PickTrump Clubs)) ]
        ]


selecting : Test
selecting =
    describe "choosing cards"
        [ test "selects clicked cards without sending anything" <|
            \_ ->
                apply [ CardSelected ace, CardSelected ten ] discarding
                    |> .selectedCards
                    |> Expect.equal (selected [ ace, ten ])
        , test "a selecting click sends nothing" <|
            \_ -> sent (CardSelected ace) discarding |> Expect.equal []
        , test "deselects a card clicked again" <|
            \_ ->
                apply [ CardSelected ace, CardSelected ten, CardSelected ace ] discarding
                    |> .selectedCards
                    |> Expect.equal (selected [ ten ])
        , test "plays a clicked card once everyone has discarded" <|
            \_ ->
                step (CardSelected ace) tricking
                    |> Expect.all
                        [ Tuple.second >> Expect.equal [ Request (GameActionRequest (Play ace)) ]
                        , Tuple.first >> .selectedCards >> Expect.equal Set.empty
                        ]
        , test "discards the selected cards in hand order and clears the selection" <|
            \_ ->
                apply [ CardSelected Joker, CardSelected ace ] discarding
                    |> step DiscardSelected
                    |> Expect.all
                        [ Tuple.second >> Expect.equal [ Request (GameActionRequest (Discard [ ace, Joker ])) ]
                        , Tuple.first >> .selectedCards >> Expect.equal Set.empty
                        ]
        , test "passes the selected cards and clears the selection" <|
            \_ ->
                apply [ CardSelected ten ] discarding
                    |> step PassSelected
                    |> Expect.all
                        [ Tuple.second >> Expect.equal [ Request (GameActionRequest (PassCards [ ten ])) ]
                        , Tuple.first >> .selectedCards >> Expect.equal Set.empty
                        ]
        , test "does not send a selected card that is no longer in the hand" <|
            \_ ->
                apply [ CardSelected (FaceCard Clubs Two), CardSelected ten ] discarding
                    |> sent DiscardSelected
                    |> Expect.equal [ Request (GameActionRequest (Discard [ ten ])) ]
        ]


other : Test
other =
    describe "other events"
        [ test "opens and closes the card values" <|
            \_ ->
                Expect.all
                    [ apply [ ToggleModal CardRanksModal ]
                        >> .modals
                        >> Expect.equal (Dict.fromList [ ( "CardRanksModal", True ) ])
                    , apply [ ToggleModal CardRanksModal, ToggleModal CardRanksModal ]
                        >> .modals
                        >> Expect.equal Dict.empty
                    ]
                    defaultInitState
        , test "notes that the socket closed" <|
            \_ ->
                apply [ SocketClosed ] defaultInitState
                    |> .session
                    |> .status
                    |> Expect.equal Reconnecting
        ]


all : Test
all =
    describe "update" [ bids, lobby, actions, selecting, other ]
