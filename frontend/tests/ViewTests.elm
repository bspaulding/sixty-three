module ViewTests exposing (all)

{-| Which controls each phase of a game shows, and what using them does.
-}

import Card exposing (Card(..))
import Dict
import Expect
import Face exposing (Face(..))
import Fixtures exposing (byId, click, gameState, inRoom, names, render, summary)
import GameAction exposing (GameAction(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Html
import Html.Attributes
import Main exposing (Model, Msg(..), defaultInitState)
import Modal exposing (Modal(..))
import Set
import Suit exposing (Suit(..))
import Team exposing (Team(..))
import Test exposing (..)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


playing : GameState -> Model
playing =
    Just >> inRoom


shows : String -> Model -> Expect.Expectation
shows words =
    render >> Query.has [ Selector.text words ]


hidesText : String -> Model -> Expect.Expectation
hidesText words =
    render >> Query.hasNot [ Selector.text words ]


count : Int -> List Selector.Selector -> Model -> Expect.Expectation
count n selectors =
    render >> Query.findAll selectors >> Query.count (Expect.equal n)


typing : List Selector.Selector -> String -> Msg -> Model -> Expect.Expectation
typing selectors input msg =
    render
        >> Query.find selectors
        >> Event.simulate (Event.input input)
        >> Event.expect msg


attribute : String -> String -> Selector.Selector
attribute key value =
    Selector.attribute (Html.Attributes.attribute key value)


lobby : Test
lobby =
    let
        unnamed =
            { defaultInitState | connId = Just "one" }

        named =
            { unnamed | playersById = names [ ( "one", "Ada" ) ] }
    in
    describe "before the game"
        [ test "asks for a name first" <|
            \_ ->
                Expect.all
                    [ typing [ byId "player-name" ] "Ada" (TempNameChanged "Ada")
                    , click "submit-player-name" SubmitName
                    , count 0 [ byId "create-room" ]
                    ]
                    unnamed
        , test "then offers to create or join a room" <|
            \_ ->
                Expect.all
                    [ click "create-room" CreateRoom
                    , click "join-room" JoinRoom
                    , typing [ attribute "name" "room-id" ] "wxyz" (TempRoomIdChanged "wxyz")
                    , count 0 [ byId "player-name" ]
                    ]
                    named
        , test "offers to start the game once in a room" <|
            \_ ->
                Expect.all
                    [ click "start-game" StartGame
                    , count 0 [ byId "create-room" ]
                    ]
                    (inRoom Nothing)
        , test "shows the room code in capitals" <|
            \_ ->
                render (inRoom Nothing)
                    |> Query.find [ byId "room-id" ]
                    |> Query.has [ Selector.text "ABCD" ]
        , describe "lists the others in the room"
            (List.map
                (\( others, sentence ) ->
                    test sentence <|
                        \_ ->
                            { named
                                | roomId = Just "abcd"
                                , playersById = names (( "one", "Ada" ) :: others)
                            }
                                |> shows sentence
                )
                [ ( [], ", all alone 😿." )
                , ( [ ( "two", "Grace" ) ], " with Grace" )
                , ( [ ( "two", "Grace" ), ( "three", "Edsger" ) ], " with Edsger and Grace" )
                , ( [ ( "two", "Grace" ), ( "three", "Edsger" ), ( "four", "Barbara" ) ], " with Barbara, Edsger, and Grace" )
                ]
            )
        ]


bidding : Test
bidding =
    describe "bidding"
        [ test "offers the bid form to the player in control" <|
            \_ ->
                Expect.all
                    [ typing [ byId "enter-bid" ] "30" (BidChanged "30")
                    , click "pass-bid" (TakeGameAction BidPass)
                    , shows "No one has bid yet."
                    ]
                    (playing gameState)
        , test "submits the number typed" <|
            \_ ->
                playing gameState
                    |> (\model -> { model | tempBid = Just 30 })
                    |> click "submit-bid" SubmitBid
        , test "tells the others whose bid they are waiting for" <|
            \_ ->
                Expect.all
                    [ shows "Waiting for a bid from Grace"
                    , shows "The bid belongs to Edsger at 30"
                    , count 0 [ byId "submit-bid" ]
                    , count 0 [ byId "pass-bid" ]
                    ]
                    (playing { gameState | playerInControl = PlayerTwo, currentBid = Just ( PlayerThree, 30 ) })
        , test "calls a player it has no name for Unknown" <|
            \_ ->
                { gameState | playerInControl = PlayerTwo }
                    |> playing
                    |> (\model -> { model | playersById = Dict.remove "two" model.playersById })
                    |> shows "Waiting for a bid from Unknown"
        ]


won : GameState
won =
    { gameState | currentBid = Just ( PlayerOne, 126 ) }


trumpSuits : List ( String, Suit )
trumpSuits =
    [ ( "select-trump-hearts", Hearts )
    , ( "select-trump-diamonds", Diamonds )
    , ( "select-trump-clubs", Clubs )
    , ( "select-trump-spades", Spades )
    ]


trumpPhase : Test
trumpPhase =
    describe "picking trump"
        [ describe "the bid winner picks"
            (List.map
                (\( elementId, suit ) ->
                    test (Suit.toString suit) <|
                        \_ -> click elementId (TakeGameAction (PickTrump suit)) (playing won)
                )
                trumpSuits
            )
        , test "everyone else waits" <|
            \_ ->
                Expect.all
                    [ shows "ok, bidding is over! waiting on trump to be selected"
                    , count 0 [ byId "select-trump-hearts" ]
                    , count 0 [ byId "discard-cards" ]
                    ]
                    (playing { won | playerInControl = PlayerTwo })
        ]


shedding : GameState
shedding =
    { won | trump = Just Clubs, hands = Dict.fromList [ ( "PlayerOne", List.repeat 7 Joker ) ] }


discardPhase : Test
discardPhase =
    describe "discarding"
        [ test "asks a player with more than six cards to select some" <|
            \_ ->
                Expect.all
                    [ shows "click on cards to select them"
                    , click "discard-cards" DiscardSelected
                    , click "pass-cards" PassSelected
                    , render >> Query.find [ byId "trump-suit" ] >> Query.has [ Selector.text "Clubs" ]
                    ]
                    (playing shedding)
        , test "marks only the selected cards" <|
            \_ ->
                playing { won | trump = Just Clubs }
                    |> (\model -> { model | selectedCards = Set.singleton (Card.toString Joker) })
                    |> Expect.all
                        [ count 1 [ Selector.class "selected" ]
                        , render >> Query.find [ byId "joker" ] >> Query.has [ Selector.class "selected" ]
                        , count 2 [ Selector.class "not-selected" ]
                        ]
        ]


hand : Test
hand =
    describe "the hand"
        [ test "shows each card held with its picture" <|
            \_ ->
                render (playing gameState)
                    |> Query.find [ Selector.class "player-hand-view" ]
                    |> Expect.all
                        [ Query.findAll [ Selector.tag "img" ] >> Query.count (Expect.equal 3)
                        , Query.find [ byId "facecard-hearts-ace" ]
                            >> Query.has [ Selector.class "hearts", attribute "src" "/cards/ace_of_hearts.svg" ]
                        , Query.find [ byId "facecard-spades-ten" ]
                            >> Query.has [ Selector.class "spades", attribute "src" "/cards/ten_of_spades.svg" ]
                        , Query.find [ byId "joker" ]
                            >> Query.has [ Selector.class "joker", attribute "src" "/cards/black_joker.svg" ]
                        ]
        , test "reports which card was clicked" <|
            \_ -> click "facecard-spades-ten" (CardSelected (FaceCard Spades Ten)) (playing gameState)
        ]


led : Dict.Dict String Card
led =
    Dict.fromList [ ( "PlayerTwo", FaceCard Clubs King ) ]


tricking : GameState
tricking =
    { won
        | trump = Just Clubs
        , handSizes = Dict.map (\_ _ -> 6) gameState.handSizes
        , tricks = [ Dict.fromList [ ( "PlayerFour", FaceCard Diamonds Two ) ] ]
        , summary = { summary | trick = Just { takenBy = PlayerFour, trickPoints = 2 } }
    }


table : List Selector.Selector
table =
    [ Selector.class "cards-in-play" ]


playPhase : Test
playPhase =
    describe "playing tricks"
        [ test "tells the player in control to play" <|
            \_ ->
                Expect.all
                    [ shows "click a card to play it"
                    , count 0 [ byId "discard-cards" ]
                    ]
                    (playing tricking)
        , test "tells the others whom they are waiting for" <|
            \_ ->
                Expect.all
                    [ shows "waiting for Edsger to play a card."
                    , hidesText "click a card to play it"
                    ]
                    (playing { tricking | playerInControl = PlayerThree })
        , test "keeps the last trick on the table until the next is led" <|
            \_ ->
                render (playing tricking)
                    |> Query.find table
                    |> Expect.all
                        [ Query.has [ byId "facecard-diamonds-two" ]
                        , Query.findAll [ Selector.tag "img" ] >> Query.count (Expect.equal 1)
                        ]
        , test "shows the cards of the current trick once led, with backs for the rest" <|
            \_ ->
                render (playing { tricking | cardsInPlay = led })
                    |> Query.find table
                    |> Expect.all
                        [ Query.has [ byId "facecard-clubs-king" ]
                        , Query.hasNot [ byId "facecard-diamonds-two" ]
                        , Query.findAll [ Selector.text Card.unicardBack ] >> Query.count (Expect.equal 3)
                        ]
        , test "opens the card values" <|
            \_ ->
                render (playing tricking)
                    |> Query.find [ Selector.tag "button", Selector.containing [ Selector.text "Show Card Values" ] ]
                    |> Event.simulate Event.click
                    |> Event.expect (ToggleModal CardRanksModal)
        , test "keeps the card values closed until asked" <|
            \_ -> count 0 [ Selector.class "card-ranks-view" ] (playing tricking)
        ]


cardValues : Test
cardValues =
    let
        open =
            playing tricking |> (\model -> { model | modals = Dict.singleton "CardRanksModal" True })

        -- Highest first, as the rules rank the trumps. The off five, the other
        -- five of trump's colour, ranks below the two and above the joker.
        ranked =
            [ ( "Ace", "1" )
            , ( "King", "25" )
            , ( "Queen", "0" )
            , ( "Jack", "1" )
            , ( "Ten", "1" )
            , ( "Nine", "9" )
            , ( "Eight", "0" )
            , ( "Seven", "0" )
            , ( "Six", "0" )
            , ( "Five", "5" )
            , ( "Four", "0" )
            , ( "Three", "0" )
            , ( "Two", "1" )
            , ( "Off Five", "5" )
            , ( "Joker", "15" )
            ]

        row index ( face, points ) =
            Query.findAll [ Selector.tag "tbody" ]
                >> Query.first
                >> Query.findAll [ Selector.tag "tr" ]
                >> Query.index index
                >> Query.children []
                >> Expect.all
                    [ Query.index 0 >> Query.contains [ Html.text face ]
                    , Query.index 1 >> Query.contains [ Html.text points ]
                    ]
    in
    describe "card values"
        [ test "lists every trump from high to low with its points" <|
            \_ ->
                render open
                    |> Query.find [ Selector.class "card-ranks-view" ]
                    |> Expect.all
                        (Query.find [ Selector.tag "tbody" ]
                            >> Query.findAll [ Selector.tag "tr" ]
                            >> Query.count (Expect.equal (List.length ranked))
                            :: List.indexedMap row ranked
                        )
        , test "lists points adding up to all sixty-three" <|
            \_ ->
                ranked
                    |> List.filterMap (Tuple.second >> String.toInt)
                    |> List.sum
                    |> Expect.equal 63
        , test "can be closed" <|
            \_ ->
                render open
                    |> Query.find [ Selector.class "modal-close" ]
                    |> Event.simulate Event.click
                    |> Event.expect (ToggleModal CardRanksModal)
        ]


endings : Test
endings =
    describe "game over"
        [ test "names the winners even with no finished round to confirm" <|
            \_ ->
                Expect.all
                    [ shows "Game is Over!"
                    , shows "Ada and Edsger win!"
                    , count 0 [ byId "play-again" ]
                    , count 0 [ byId "submit-bid" ]
                    , count 0 [ Selector.class "player-hand-view" ]
                    ]
                    (playing { gameState | summary = { summary | winner = Just TeamOneThree } })
        , test "shows the bid and trump of a finished round" <|
            \_ ->
                Expect.all
                    [ shows "The bid belongs to Ada at 126"
                    , render >> Query.find [ byId "trump-suit" ] >> Query.has [ Selector.text "Clubs" ]
                    ]
                    (playing
                        { tricking
                            | summary =
                                { summary | finishedRound = Just { roundScores = ( 1, 2 ), stillToConfirm = [ PlayerOne ] } }
                        }
                    )
        ]


all : Test
all =
    describe "view" [ lobby, bidding, trumpPhase, discardPhase, hand, playPhase, cardValues, endings ]
