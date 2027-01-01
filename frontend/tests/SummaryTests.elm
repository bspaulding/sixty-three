module SummaryTests exposing (all)

{-| The view shows the scores, the finished trick and the end of the game as
the backend's summary reports them.
-}

import Card exposing (Card(..))
import Dict
import Face exposing (Face(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Main exposing (Model, defaultInitState)
import Suit exposing (Suit(..))
import Summary exposing (Summary)
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


playing : Summary -> GameState
playing summary =
    { playerInControl = PlayerTwo
    , hands = Dict.fromList [ ( "PlayerOne", List.repeat 5 (FaceCard Clubs Two) ) ]
    , handSizes = Dict.fromList [ ( "PlayerOne", 5 ) ]
    , cardsInPlay = Dict.empty
    , trump = Just Spades
    , currentBid = Just ( PlayerOne, 30 )
    , playersByConnId = Dict.fromList [ ( "one", PlayerOne ), ( "two", PlayerTwo ) ]
    , bidPassed = Dict.fromList [ ( "PlayerTwo", True ), ( "PlayerThree", True ), ( "PlayerFour", True ) ]
    , tricks = [ Dict.fromList [ ( "PlayerOne", Joker ) ] ]
    , previousRounds = []
    , summary = summary
    }


inProgress : Summary
inProgress =
    { teamScores = ( 41, -30 ), gameOver = False, trick = Nothing }


modelFor : GameState -> Model
modelFor state =
    { defaultInitState
        | connId = Just "one"
        , roomId = Just "room"
        , playersById = Dict.fromList [ ( "two", { id = "two", name = "Grace" } ) ]
        , gameState = Just state
    }


render : Summary -> Query.Single Main.Msg
render =
    playing >> modelFor >> Main.view >> Query.fromHtml


all : Test
all =
    describe "view of the summary"
        [ test "shows each team's score" <|
            \_ ->
                render inProgress
                    |> Query.find [ Selector.class "scores" ]
                    |> Query.has [ Selector.text "41", Selector.text "-30" ]
        , test "says who takes the finished trick and for how much" <|
            \_ ->
                render { inProgress | trick = Just { takenBy = PlayerTwo, trickPoints = 40 } }
                    |> Query.find [ Selector.class "winning-player" ]
                    |> Query.has [ Selector.text "Grace takes the trick for 40 points." ]
        , test "says nothing of a trick when there is no finished one" <|
            \_ ->
                render inProgress
                    |> Query.find [ Selector.class "winning-player" ]
                    |> Query.hasNot [ Selector.containing [ Selector.text "takes the trick" ] ]
        , test "shows the game is over" <|
            \_ ->
                render { inProgress | gameOver = True }
                    |> Query.has [ Selector.text "Game is Over!" ]
        ]
