module PlayerViewTests exposing (all)

{-| The server sends a player their own hand only, with a count of everyone's
cards, so the phases that depend on other hands must go by the counts.
-}

import Card exposing (Card(..))
import Dict
import Face exposing (Face(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Main exposing (Model, defaultInitState)
import Session
import Suit exposing (Suit(..))
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


{-| What PlayerOne is sent after trump is picked, holding six cards.
-}
holding : List ( String, Int ) -> GameState
holding handSizes =
    { playerInControl = PlayerOne
    , hands = Dict.fromList [ ( "PlayerOne", List.repeat 6 (FaceCard Clubs Two) ) ]
    , handSizes = Dict.fromList handSizes
    , cardsInPlay = Dict.empty
    , trump = Just Spades
    , currentBid = Just ( PlayerOne, 30 )
    , playersByConnId = Dict.fromList [ ( "one", PlayerOne ), ( "two", PlayerTwo ) ]
    , bidPassed = Dict.fromList [ ( "PlayerTwo", True ), ( "PlayerThree", True ), ( "PlayerFour", True ) ]
    , tricks = []
    , previousRounds = []
    , summary = { teamScores = ( 0, 0 ), winner = Nothing, trick = Nothing, finishedRound = Nothing }
    }


stillShedding : GameState
stillShedding =
    holding [ ( "PlayerOne", 6 ), ( "PlayerTwo", 11 ), ( "PlayerThree", 6 ), ( "PlayerFour", 6 ) ]


everyoneShed : GameState
everyoneShed =
    holding [ ( "PlayerOne", 6 ), ( "PlayerTwo", 6 ), ( "PlayerThree", 6 ), ( "PlayerFour", 6 ) ]


modelFor : GameState -> Model
modelFor state =
    { defaultInitState
        | connId = Just "one"
        , roomId = Just "room"
        , gameState = Just state
        , session = Session.connected
    }


render : GameState -> Query.Single Main.Msg
render =
    modelFor >> Main.view >> Query.fromHtml


all : Test
all =
    describe "a view of only one's own hand"
        [ test "waits for a player who still has cards to shed" <|
            \_ ->
                render stillShedding
                    |> Query.has [ Selector.text "you have discarded! waiting for everyone else..." ]
        , test "plays once every hand is down to six" <|
            \_ ->
                render everyoneShed
                    |> Query.has [ Selector.text "tap a card, then confirm to play it" ]
        ]
