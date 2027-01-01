module Summary exposing (Summary, Trick, decode)

{-| What the backend works out from the state, so that the scoring rules live
only there.
-}

import GamePlayer exposing (GamePlayer)
import Json.Decode as D
import Team exposing (Team)


type alias Summary =
    { -- Players one and three, then players two and four.
      teamScores : ( Int, Int )

    -- Nobody until the game is over.
    , winner : Maybe Team

    -- The trick just finished, until the next one is led.
    , trick : Maybe Trick
    }


type alias Trick =
    { takenBy : GamePlayer
    , trickPoints : Int
    }


decode : D.Decoder Summary
decode =
    D.map3 Summary
        (D.field "teamScores" (D.map2 Tuple.pair (D.index 0 D.int) (D.index 1 D.int)))
        (D.field "winner" (D.nullable Team.decode))
        (D.field "trick" (D.nullable trickDecoder))


trickDecoder : D.Decoder Trick
trickDecoder =
    D.map2 Trick
        (D.field "takenBy" GamePlayer.decode)
        (D.field "trickPoints" D.int)
