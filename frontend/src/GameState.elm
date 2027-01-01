module GameState exposing (..)

import Card
import Dict
import GamePlayer exposing (GamePlayer)
import HaskellMapDecoder exposing (haskellMap)
import Json.Decode as D
import Json.Decode.Pipeline as DP
import Round exposing (Round)
import Suit exposing (Suit)
import Summary exposing (Summary)


type alias GameState =
    { playerInControl : GamePlayer

    -- Only this player's own hand is sent; `handSizes` counts everyone's.
    , hands : Dict.Dict String (List Card.Card)
    , handSizes : Dict.Dict String Int
    , cardsInPlay : Dict.Dict String Card.Card
    , trump : Maybe Suit
    , currentBid : Maybe ( GamePlayer, Int )
    , playersByConnId : Dict.Dict String GamePlayer
    , bidPassed : Dict.Dict String Bool
    , tricks : List (Dict.Dict String Card.Card)
    , previousRounds : List Round
    , summary : Summary
    }


decode : D.Decoder GameState
decode =
    D.succeed GameState
        |> DP.required "playerInControl" GamePlayer.decode
        |> DP.required "hands" (haskellMap D.string (D.list Card.cardDecoder))
        |> DP.required "handSizes" (haskellMap D.string D.int)
        |> DP.required "cardsInPlay" (haskellMap D.string Card.cardDecoder)
        |> DP.required "trump" (D.maybe Suit.decode)
        |> DP.required "currentBid" (D.maybe (D.map2 Tuple.pair (D.index 0 GamePlayer.decode) (D.index 1 D.int)))
        |> DP.required "playersByConnId" (D.dict GamePlayer.decode)
        |> DP.required "bidPassed" (haskellMap D.string D.bool)
        |> DP.required "tricks" (D.list (haskellMap D.string Card.cardDecoder))
        |> DP.required "previousRounds" (D.list Round.decode)
        |> DP.required "summary" Summary.decode


{-| Mirrors the backend's `getBiddingComplete`: a double 63 cannot be outbid,
so it ends bidding on its own; otherwise three players must pass.
-}
biddingOver : GameState -> Bool
biddingOver game =
    isDoubleSixtyThree game.currentBid || passCount game.bidPassed == 3


isDoubleSixtyThree : Maybe ( GamePlayer, Int ) -> Bool
isDoubleSixtyThree =
    Maybe.map Tuple.second >> (==) (Just 126)


passCount : Dict.Dict String Bool -> Int
passCount =
    Dict.filter (\_ passed -> passed) >> Dict.size


allPlayersDiscarded : GameState -> Bool
allPlayersDiscarded game =
    game.handSizes
        |> Dict.values
        |> List.all (\x -> x <= 6)


trumpSelected : GameState -> Bool
trumpSelected game =
    game.trump /= Nothing
