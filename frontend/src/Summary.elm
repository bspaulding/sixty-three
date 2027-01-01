module Summary exposing (FinishedRound, Summary, Trick, decode)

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

    -- The round on show between its last card and the next deal.
    , finishedRound : Maybe FinishedRound
    }


type alias FinishedRound =
    { -- What the round was worth to players one and three, then two and four.
      roundScores : ( Int, Int )

    -- To the next hand, or to playing again if the round ended the game.
    , stillToConfirm : List GamePlayer
    }


type alias Trick =
    { takenBy : GamePlayer
    , trickPoints : Int
    }


decode : D.Decoder Summary
decode =
    D.map4 Summary
        (D.field "teamScores" scoresDecoder)
        (D.field "winner" (D.nullable Team.decode))
        (D.field "trick" (D.nullable trickDecoder))
        (D.field "finishedRound" (D.nullable finishedRoundDecoder))


scoresDecoder : D.Decoder ( Int, Int )
scoresDecoder =
    D.map2 Tuple.pair (D.index 0 D.int) (D.index 1 D.int)


finishedRoundDecoder : D.Decoder FinishedRound
finishedRoundDecoder =
    D.map2 FinishedRound
        (D.field "roundScores" scoresDecoder)
        (D.field "stillToConfirm" (D.list GamePlayer.decode))


trickDecoder : D.Decoder Trick
trickDecoder =
    D.map2 Trick
        (D.field "takenBy" GamePlayer.decode)
        (D.field "trickPoints" D.int)
