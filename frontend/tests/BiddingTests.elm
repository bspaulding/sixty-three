module BiddingTests exposing (all)

import Card exposing (Card(..))
import Dict
import Expect
import Face exposing (Face(..))
import GamePlayer exposing (GamePlayer(..))
import GameState exposing (GameState)
import Html.Attributes
import Main exposing (Model, defaultInitState)
import Suit exposing (Suit(..))
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector exposing (Selector)


passes : List GamePlayer -> Dict.Dict String Bool
passes =
    List.map (\player -> ( GamePlayer.toString player, True )) >> Dict.fromList


bidding : Maybe ( GamePlayer, Int ) -> List GamePlayer -> GameState
bidding currentBid passed =
    { playerInControl = PlayerOne
    , hands = Dict.fromList [ ( "PlayerOne", List.repeat 12 (FaceCard Clubs Two) ) ]
    , handSizes = Dict.fromList [ ( "PlayerOne", 12 ) ]
    , cardsInPlay = Dict.empty
    , trump = Nothing
    , currentBid = currentBid
    , playersByConnId = Dict.fromList [ ( "one", PlayerOne ) ]
    , bidPassed = passes passed
    , tricks = []
    , previousRounds = []
    , summary = { teamScores = ( 0, 0 ), winner = Nothing, trick = Nothing, finishedRound = Nothing }
    }


doubleSixtyThree : GameState
doubleSixtyThree =
    bidding (Just ( PlayerOne, 126 )) []


threePasses : GameState
threePasses =
    bidding (Just ( PlayerOne, 40 )) [ PlayerTwo, PlayerThree, PlayerFour ]


modelFor : GameState -> Model
modelFor state =
    { defaultInitState
        | connId = Just "one"
        , roomId = Just "room"
        , gameState = Just state
    }


render : GameState -> Query.Single Main.Msg
render =
    modelFor >> Main.view >> Query.fromHtml


byId : String -> Selector
byId =
    Html.Attributes.id >> Selector.attribute


has : String -> GameState -> Expect.Expectation
has elementId =
    render >> Query.findAll [ byId elementId ] >> Query.count (Expect.equal 1)


hasNot : String -> GameState -> Expect.Expectation
hasNot elementId =
    render >> Query.findAll [ byId elementId ] >> Query.count (Expect.equal 0)


{-| Trump is picked and every hand is down to six cards.
-}
readyToPlay : GameState -> GameState
readyToPlay state =
    { state
        | trump = Just Hearts
        , hands = Dict.fromList [ ( "PlayerOne", List.repeat 6 (FaceCard Clubs Two) ) ]
        , handSizes = Dict.fromList [ ( "PlayerOne", 6 ) ]
    }


all : Test
all =
    describe "bidding completion"
        [ describe "biddingOver"
            [ test "is over after three passes" <|
                \_ -> GameState.biddingOver threePasses |> Expect.equal True
            , test "is over after a double 63 bid with no passes" <|
                \_ -> GameState.biddingOver doubleSixtyThree |> Expect.equal True
            , test "is not over with a lower bid and two passes" <|
                \_ ->
                    bidding (Just ( PlayerOne, 63 )) [ PlayerTwo, PlayerThree ]
                        |> GameState.biddingOver
                        |> Expect.equal False
            , test "is not over before anyone bids" <|
                \_ -> GameState.biddingOver (bidding Nothing []) |> Expect.equal False
            ]
        , describe "view after a double 63 bid"
            [ test "offers the trump picker" <|
                \_ -> has "select-trump-hearts" doubleSixtyThree
            , test "hides the bid form" <|
                \_ -> hasNot "submit-bid" doubleSixtyThree
            , test "offers discard and pass once trump is selected" <|
                \_ -> has "discard-cards" { doubleSixtyThree | trump = Just Hearts }
            , test "plays a clicked card once everyone has discarded" <|
                \_ ->
                    Main.weAreTricking (modelFor (readyToPlay doubleSixtyThree))
                        |> Expect.equal True
            ]
        , describe "view after three passes"
            [ test "offers the trump picker" <|
                \_ -> has "select-trump-hearts" threePasses
            , test "hides the bid form" <|
                \_ -> hasNot "submit-bid" threePasses
            ]
        ]
