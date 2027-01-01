module HandTests exposing (all)

{-| Paging through the hand, and popping a card up before playing it.
-}

import Card exposing (Card(..))
import Dict
import Expect
import Face exposing (Face(..))
import Fixtures exposing (byId, click, gameState, inRoom, render, summary)
import GameAction exposing (GameAction(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Hand
import Main exposing (Model, Msg(..), Outgoing(..), step)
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


seventeen : List Card
seventeen =
    List.map (FaceCard Hearts) Face.faces ++ [ Joker, FaceCard Spades Two, FaceCard Spades Three, FaceCard Spades Four ]


tricking : GameState
tricking =
    { gameState
        | trump = Just Hearts
        , currentBid = Just ( PlayerOne, 126 )
        , handSizes = Dict.map (\_ _ -> 6) gameState.handSizes
    }


holding : List Card -> GameState -> GameState
holding cards state =
    { state | hands = Dict.singleton "PlayerOne" cards }


playing : GameState -> Model
playing =
    Just >> inRoom


shedding : Model
shedding =
    playing (holding seventeen { gameState | trump = Just Hearts, currentBid = Just ( PlayerOne, 126 ) })


apply : List Msg -> Model -> Model
apply msgs model =
    List.foldl (\msg -> step msg >> Tuple.first) model msgs


sent : Msg -> Model -> List Outgoing
sent msg =
    step msg >> Tuple.second


popped : Model -> Maybe Card
popped =
    .hand >> Hand.popped


{-| A popped ace, after which the game moves on.
-}
poppedThen : GameState -> Model
poppedThen next =
    playing tricking
        |> apply [ CardSelected ace ]
        |> (\model -> { model | gameState = Just next })
        |> apply [ NoOp ]


count : Int -> List Selector.Selector -> Model -> Expect.Expectation
count n selectors =
    render >> Query.findAll selectors >> Query.count (Expect.equal n)


popping : Test
popping =
    describe "playing a card"
        [ test "a single tap pops the card and sends nothing" <|
            \_ ->
                step (CardSelected ace) (playing tricking)
                    |> Expect.all
                        [ Tuple.second >> Expect.equal []
                        , Tuple.first >> popped >> Expect.equal (Just ace)
                        ]
        , test "tapping again and again never plays" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace, CardSelected ace ]
                    |> sent (CardSelected ace)
                    |> Expect.equal []
        , test "offers a confirmation only once a card is popped" <|
            \_ ->
                Expect.all
                    [ count 0 [ byId "confirm-play" ]
                    , apply [ CardSelected ace ] >> click "confirm-play" (PlayConfirmed ace)
                    ]
                    (playing tricking)
        , test "confirming plays the popped card and puts nothing in its place" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace ]
                    |> step (PlayConfirmed ace)
                    |> Expect.all
                        [ Tuple.second >> Expect.equal [ Request (GameActionRequest (Play ace)) ]
                        , Tuple.first >> popped >> Expect.equal Nothing
                        ]
        , test "will not play a card which is not the popped one" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace ]
                    |> sent (PlayConfirmed ten)
                    |> Expect.equal []
        , test "tapping another card pops that one instead" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace, CardSelected ten ]
                    |> popped
                    |> Expect.equal (Just ten)
        , test "tapping the popped card puts it back" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace, CardSelected ace ]
                    |> popped
                    |> Expect.equal Nothing
        , test "tapping elsewhere puts it back" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace ]
                    |> render
                    |> Event.simulate Event.click
                    |> Event.expect CardDismissed
        , test "a dismissed card is no longer popped" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace, CardDismissed ]
                    |> popped
                    |> Expect.equal Nothing
        , test "cannot pop a card out of turn" <|
            \_ ->
                playing { tricking | playerInControl = PlayerTwo }
                    |> apply [ CardSelected ace ]
                    |> popped
                    |> Expect.equal Nothing
        , test "cannot pop a card while bidding" <|
            \_ ->
                playing gameState
                    |> apply [ CardSelected ace ]
                    |> Expect.all
                        [ popped >> Expect.equal Nothing
                        , .selectedCards >> Expect.equal (inRoom Nothing).selectedCards
                        ]
        ]


invalidation : Test
invalidation =
    describe "a popped card does not outlive"
        [ test "nothing, while it can still be played" <|
            \_ -> poppedThen tricking |> popped |> Expect.equal (Just ace)
        , test "the turn" <|
            \_ -> poppedThen { tricking | playerInControl = PlayerTwo } |> popped |> Expect.equal Nothing
        , test "the card leaving the hand" <|
            \_ -> poppedThen (holding [ ten ] tricking) |> popped |> Expect.equal Nothing
        , test "the round" <|
            \_ ->
                poppedThen
                    { tricking
                        | summary =
                            { summary | finishedRound = Just { roundScores = ( 1, 2 ), stillToConfirm = [ PlayerOne ] } }
                    }
                    |> popped
                    |> Expect.equal Nothing
        , test "a new deal" <|
            \_ -> poppedThen gameState |> popped |> Expect.equal Nothing
        , test "someone leaving the game" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace ]
                    |> (\model -> { model | departed = [ { connId = "two", name = "Grace" } ] })
                    |> apply [ NoOp ]
                    |> popped
                    |> Expect.equal Nothing
        ]


paging : Test
paging =
    describe "pages"
        [ test "split a hand of seventeen into three, losing none" <|
            \_ ->
                Hand.paginate seventeen
                    |> Expect.all
                        [ List.map List.length >> Expect.equal [ 6, 6, 5 ]
                        , List.concat >> Expect.equal seventeen
                        ]
        , test "put the whole hand in the document, showing one page" <|
            \_ ->
                shedding
                    |> Expect.all
                        [ count 17 [ Selector.class "card" ]
                        , count 3 [ Selector.class "hand-page" ]
                        , count 2 [ Selector.class "offstage" ]
                        ]
        , test "peek forward from the first page only" <|
            \_ ->
                shedding
                    |> Expect.all
                        [ click "next-cards" (HandPageShown 1)
                        , count 0 [ byId "previous-cards" ]
                        , render >> Query.has [ Selector.text "1 / 3" ]
                        ]
        , test "peek both ways from the middle" <|
            \_ ->
                apply [ HandPageShown 1 ] shedding
                    |> Expect.all
                        [ click "previous-cards" (HandPageShown 0)
                        , click "next-cards" (HandPageShown 2)
                        , render >> Query.has [ Selector.text "2 / 3" ]
                        ]
        , test "a short hand has no paging" <|
            \_ ->
                playing tricking
                    |> Expect.all
                        [ count 0 [ byId "next-cards" ]
                        , count 0 [ Selector.class "page-indicator" ]
                        ]
        , test "go back when the hand no longer reaches them" <|
            \_ ->
                shedding
                    |> apply [ HandPageShown 2 ]
                    |> (\model -> { model | gameState = Just tricking })
                    |> apply [ NoOp ]
                    |> .hand
                    |> Expect.equal Hand.init
        , test "turning the page puts a popped card back" <|
            \_ ->
                playing tricking
                    |> apply [ CardSelected ace, HandPageShown 0 ]
                    |> popped
                    |> Expect.equal Nothing
        ]


choosing : Test
choosing =
    describe "shedding"
        [ test "keeps choices made on other pages, and counts them" <|
            \_ ->
                shedding
                    |> apply [ CardSelected ace, HandPageShown 2, CardSelected (FaceCard Spades Four) ]
                    |> Expect.all
                        [ render >> Query.has [ Selector.text "2 selected" ]
                        , sent DiscardSelected
                            >> Expect.equal [ Request (GameActionRequest (Discard [ ace, FaceCard Spades Four ])) ]
                        ]
        , test "offers no play button" <|
            \_ -> count 0 [ byId "confirm-play" ] (apply [ CardSelected ace ] shedding)
        ]


all : Test
all =
    describe "hand" [ popping, invalidation, paging, choosing ]
