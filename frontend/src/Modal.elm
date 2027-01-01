module Modal exposing (..)


type Modal
    = CardRanksModal
    | LeaveGameModal


id : Modal -> String
id modal =
    case modal of
        CardRanksModal ->
            "CardRanksModal"

        LeaveGameModal ->
            "LeaveGameModal"
