module Team exposing (Team(..), decode, seats)

{-| Partners sit opposite each other and score together.
-}

import GamePlayer exposing (GamePlayer(..))
import Json.Decode as D


type Team
    = TeamOneThree
    | TeamTwoFour


seats : Team -> ( GamePlayer, GamePlayer )
seats team =
    case team of
        TeamOneThree ->
            ( PlayerOne, PlayerThree )

        TeamTwoFour ->
            ( PlayerTwo, PlayerFour )


decode : D.Decoder Team
decode =
    D.string
        |> D.andThen
            (\teamString ->
                case teamString of
                    "TeamOneThree" ->
                        D.succeed TeamOneThree

                    "TeamTwoFour" ->
                        D.succeed TeamTwoFour

                    _ ->
                        D.fail ("Could not decode a Team from '" ++ teamString ++ "'")
            )
