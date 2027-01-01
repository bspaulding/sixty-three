module Fixtures exposing (byId, click, gameState, hand, inRoom, names, render, seats, summary)

{-| A four player game seen by PlayerOne (connection "one"), to be altered with
record updates.
-}

import Card exposing (Card(..))
import Dict exposing (Dict)
import Expect
import Face exposing (Face(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Main exposing (Model, Msg, defaultInitState)
import Suit exposing (Suit(..))
import Summary exposing (Summary)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


seats : Dict String GamePlayer
seats =
    Dict.fromList [ ( "one", PlayerOne ), ( "two", PlayerTwo ), ( "three", PlayerThree ), ( "four", PlayerFour ) ]


names : List ( String, String ) -> Dict String Main.Player
names =
    List.map (\( connId, name ) -> ( connId, Main.Player connId name )) >> Dict.fromList


hand : List Card
hand =
    [ FaceCard Hearts Ace, FaceCard Spades Ten, Joker ]


summary : Summary
summary =
    { teamScores = ( 0, 0 ), winner = Nothing, trick = Nothing, finishedRound = Nothing }


gameState : GameState
gameState =
    { playerInControl = PlayerOne
    , hands = Dict.fromList [ ( "PlayerOne", hand ) ]
    , handSizes = sizes 12
    , cardsInPlay = Dict.empty
    , trump = Nothing
    , currentBid = Nothing
    , playersByConnId = seats
    , bidPassed = Dict.empty
    , tricks = []
    , previousRounds = []
    , summary = summary
    }


sizes : Int -> Dict String Int
sizes n =
    Dict.fromList (List.map (\seat -> ( GamePlayer.toString seat, n )) (Dict.values seats))


{-| PlayerOne named Ada, in a room with three others.
-}
inRoom : Maybe GameState -> Model
inRoom state =
    { defaultInitState
        | connId = Just "one"
        , roomId = Just "abcd"
        , playersById = names [ ( "one", "Ada" ), ( "two", "Grace" ), ( "three", "Edsger" ), ( "four", "Barbara" ) ]
        , gameState = state
    }


render : Model -> Query.Single Msg
render =
    Main.view >> Query.fromHtml


byId : String -> Selector.Selector
byId =
    Selector.id


click : String -> Msg -> Model -> Expect.Expectation
click elementId msg =
    render
        >> Query.find [ byId elementId ]
        >> Event.simulate Event.click
        >> Event.expect msg
