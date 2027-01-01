module RoundOverTests exposing (all)

{-| Between the last card of a round and the next deal, the last trick stays on
the table until all four players have confirmed.
-}

import Card exposing (Card(..))
import Dict
import Expect
import Face exposing (Face(..))
import GameAction exposing (GameAction(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Main exposing (Model, Msg(..), defaultInitState)
import Session
import Suit exposing (Suit(..))
import Team exposing (Team(..))
import Test exposing (..)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


finished : List GamePlayer -> GameState
finished stillToConfirm =
    { playerInControl = PlayerTwo
    , hands = Dict.fromList [ ( "PlayerOne", [] ) ]
    , handSizes = Dict.fromList [ ( "PlayerOne", 0 ), ( "PlayerTwo", 0 ), ( "PlayerThree", 0 ), ( "PlayerFour", 0 ) ]
    , cardsInPlay = Dict.empty
    , trump = Just Spades
    , currentBid = Just ( PlayerTwo, 30 )
    , playersByConnId = Dict.fromList [ ( "one", PlayerOne ), ( "two", PlayerTwo ), ( "three", PlayerThree ), ( "four", PlayerFour ) ]
    , bidPassed = Dict.fromList [ ( "PlayerOne", True ), ( "PlayerThree", True ), ( "PlayerFour", True ) ]
    , tricks =
        [ Dict.fromList
            [ ( "PlayerOne", FaceCard Hearts Ace )
            , ( "PlayerTwo", FaceCard Spades King )
            , ( "PlayerThree", FaceCard Hearts Two )
            , ( "PlayerFour", Joker )
            ]
        ]
    , previousRounds = []
    , summary =
        { teamScores = ( 73, 90 )
        , winner = Nothing
        , trick = Just { takenBy = PlayerTwo, trickPoints = 40 }
        , finishedRound = Just { roundScores = ( 23, 40 ), stillToConfirm = stillToConfirm }
        }
    }


won : List GamePlayer -> GameState
won stillToConfirm =
    let
        state =
            finished stillToConfirm

        summary =
            state.summary
    in
    { state | summary = { summary | winner = Just TeamTwoFour } }


modelFor : GameState -> Model
modelFor state =
    { defaultInitState
        | connId = Just "one"
        , roomId = Just "room"
        , playersById =
            Dict.fromList
                (List.map (\name -> ( name, { id = name, name = name } )) [ "one", "two", "three", "four" ])
        , gameState = Just state
        , session = Session.connected
    }


render : GameState -> Query.Single Msg
render =
    modelFor >> Main.view >> Query.fromHtml


confirmButton : List Selector.Selector
confirmButton =
    [ Selector.id "confirm-round" ]


playAgainButton : List Selector.Selector
playAgainButton =
    [ Selector.id "play-again" ]


{-| What a connection that joined after the game started sees.
-}
unseated : Query.Single Msg
unseated =
    modelFor (finished [ PlayerOne ])
        |> (\model -> { model | connId = Just "five" })
        |> Main.view
        |> Query.fromHtml


showsLastTrick : GameState -> Test
showsLastTrick state =
    describe "the finished round"
        [ test "keeps the four cards of the last trick on the table" <|
            \_ ->
                render state
                    |> Query.find [ Selector.class "cards-in-play" ]
                    |> Query.findAll [ Selector.tag "img" ]
                    |> Query.count (Expect.equal 4)
        , test "says who took it" <|
            \_ ->
                render state
                    |> Query.has [ Selector.text "two takes the trick for 40 points." ]
        , test "shows what the round was worth" <|
            \_ ->
                render state
                    |> Query.find [ Selector.class "round-scores" ]
                    |> Query.has [ Selector.text "23", Selector.text "40" ]
        , test "shows the totals" <|
            \_ ->
                render state
                    |> Query.find [ Selector.class "scores" ]
                    |> Query.has [ Selector.text "73", Selector.text "90" ]
        ]


all : Test
all =
    describe "between rounds"
        [ describe "while waiting" [ showsLastTrick (finished [ PlayerOne, PlayerThree ]) ]
        , describe "when the game is over" [ showsLastTrick (won [ PlayerOne ]) ]
        , test "names who is still to confirm" <|
            \_ ->
                render (finished [ PlayerOne, PlayerThree ])
                    |> Query.has [ Selector.text "Still to confirm: one, three" ]
        , test "lets a player who has not confirmed do so" <|
            \_ ->
                render (finished [ PlayerOne ])
                    |> Query.find confirmButton
                    |> Event.simulate Event.click
                    |> Event.expect (TakeGameAction Confirm)
        , test "offers nothing more to a player who has confirmed" <|
            \_ ->
                render (finished [ PlayerThree ])
                    |> Query.hasNot confirmButton
        , test "offers to play again once the game is over" <|
            \_ ->
                render (won [ PlayerOne ])
                    |> Query.find playAgainButton
                    |> Event.simulate Event.click
                    |> Event.expect (TakeGameAction Confirm)
        , test "does not offer another hand once the game is over" <|
            \_ ->
                render (won [ PlayerOne ])
                    |> Query.hasNot confirmButton
        , test "offers nothing more to a player who has agreed to play again" <|
            \_ ->
                render (won [ PlayerThree ])
                    |> Query.hasNot playAgainButton
        , test "names who is still to agree to play again" <|
            \_ ->
                render (won [ PlayerTwo, PlayerFour ])
                    |> Query.has [ Selector.text "Still to confirm: two, four" ]
        , test "does not offer a connection without a seat to start a game" <|
            \_ -> unseated |> Query.hasNot [ Selector.id "start-game" ]
        , test "tells a connection without a seat that there is none" <|
            \_ ->
                unseated
                    |> Query.has [ Selector.text "This game has already started, so there is no seat for you." ]
        , test "does not react to a click on a card of the last trick" <|
            \_ ->
                render (finished [ PlayerOne ])
                    |> Query.find [ Selector.id "joker" ]
                    |> Event.simulate Event.click
                    |> Event.toResult
                    |> Expect.err
        ]
