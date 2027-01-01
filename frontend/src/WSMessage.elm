port module WSMessage exposing (..)

import Dict
import GameAction exposing (GameAction)
import GameState
import Json.Decode as D
import Json.Encode as E


port sendMessage : String -> Cmd msg


type alias ConnId =
    String


type alias RoomId =
    String


type WSMessage
    = ErrorResponse String
    | IdentifyConnection ConnId
    | CreateRoomResponse RoomId
    | PlayerJoinedRoom ConnId String
    | JoinedRoomResponse RoomId (Dict.Dict ConnId String) (List Departure)
    | PlayerNameChanged ConnId String
    | State GameState.GameState
    | SessionToken Token
    | Resumed Snapshot
    | ResumeRejected
    | SessionTakenOver
    | PlayerLeftRoom ConnId (List Departure)
    | LeftRoom
    | SeatsChanged (List Seat)
      -- Who in the room is to be shown as disconnected.
    | ConnectionsChanged (List ConnId)


{-| Who is in one place at the table.
-}
type Seat
    = CpuSeat
    | PersonSeat ConnId


{-| What to call the computer player that a game knows by this id, if it is one.
The number is that of the seat it took.
-}
cpuName : ConnId -> Maybe String
cpuName connId =
    if String.startsWith "cpu-" connId then
        Just ("CPU " ++ String.dropLeft 4 connId)

    else
        Nothing


{-| Two seats of a room to exchange, numbered from one.
-}
type alias Swap =
    { roomCode : RoomId
    , seat : Int
    , otherSeat : Int
    }


{-| A player who gave up their seat, by the name they had then.
-}
type alias Departure =
    { connId : ConnId
    , name : String
    }


{-| The secret that lets this browser take its seat back.
-}
type alias Token =
    String


{-| Everything needed to redraw the screen after rejoining.
-}
type alias Snapshot =
    { connId : ConnId
    , roomId : Maybe RoomId
    , playerNamesById : Dict.Dict ConnId String
    , state : Maybe GameState.GameState
    , departed : List Departure

    -- Empty outside a room.
    , seats : List Seat
    }


type alias Resume =
    { token : Token
    , tabId : String
    , reconnect : Bool
    }


snapshotDecoder : D.Decoder Snapshot
snapshotDecoder =
    D.map6 Snapshot
        (D.field "connId" D.string)
        (D.field "roomId" (D.nullable D.string))
        (D.field "playerNamesById" (D.dict D.string))
        (D.field "state" (D.nullable GameState.decode))
        (D.field "departed" departuresDecoder)
        (D.field "seats" seatsDecoder)


seatsDecoder : D.Decoder (List Seat)
seatsDecoder =
    D.list (D.field "type" D.string |> D.andThen seatDecoder)


seatDecoder : String -> D.Decoder Seat
seatDecoder type_ =
    case type_ of
        "Cpu" ->
            D.succeed CpuSeat

        "Person" ->
            D.map PersonSeat (D.field "connId" D.string)

        _ ->
            D.fail <| "Unknown seat type '" ++ type_ ++ "'"


departuresDecoder : D.Decoder (List Departure)
departuresDecoder =
    D.list
        (D.map2 Departure
            (D.field "connId" D.string)
            (D.field "name" D.string)
        )



-- | GameUpdated (List ConnId) (List ConnId) ConnId ConnId ConnId ConnId String (List String) (List String) Int Int Possession


socketDecoder : D.Decoder WSMessage
socketDecoder =
    D.field "type" D.string
        |> D.andThen wsMessageDecoder


wsMessageDecoder : String -> D.Decoder WSMessage
wsMessageDecoder type_ =
    case type_ of
        "IdentifyConnection" ->
            D.map IdentifyConnection (D.field "payload" D.string)

        "ErrorResponse" ->
            D.map ErrorResponse (D.field "payload" D.string)

        "CreateRoomResponse" ->
            D.map CreateRoomResponse (D.field "roomId" D.string)

        "PlayerJoinedRoom" ->
            D.map2 PlayerJoinedRoom (D.field "connId" D.string) (D.field "name" D.string)

        "JoinedRoom" ->
            D.map3 JoinedRoomResponse
                (D.field "roomId" D.string)
                (D.field "playerNamesById" (D.dict D.string))
                (D.field "departed" departuresDecoder)

        "PlayerNameChanged" ->
            D.map2 PlayerNameChanged (D.field "connId" D.string) (D.field "name" D.string)

        "State" ->
            D.map State (D.field "payload" GameState.decode)

        "SessionToken" ->
            D.map SessionToken (D.field "payload" D.string)

        "Resumed" ->
            D.map Resumed (D.field "payload" snapshotDecoder)

        "ResumeRejected" ->
            D.succeed ResumeRejected

        "SessionTakenOver" ->
            D.succeed SessionTakenOver

        "PlayerLeftRoom" ->
            D.map2 PlayerLeftRoom (D.field "connId" D.string) (D.field "departed" departuresDecoder)

        "LeftRoom" ->
            D.succeed LeftRoom

        "SeatsChanged" ->
            D.map SeatsChanged (D.field "seats" seatsDecoder)

        "ConnectionsChanged" ->
            D.map ConnectionsChanged (D.field "disconnected" (D.list D.string))

        _ ->
            D.fail <| "Unknown message type '" ++ type_ ++ "'"


type Request
    = CreateRoomRequest
    | JoinRoomRequest RoomId
    | SetPlayerNameRequest String
    | InitRoomRequest RoomId
    | LeaveRoomRequest RoomId
    | SwapSeatsRequest Swap
    | GameActionRequest GameAction
    | ResumeRequest Resume


encodeRequest : Request -> E.Value
encodeRequest request =
    case request of
        CreateRoomRequest ->
            E.object [ ( "type", E.string "CreateRoom" ) ]

        JoinRoomRequest roomId ->
            tagged "JoinRoom" (E.string roomId)

        SetPlayerNameRequest name ->
            tagged "SetPlayerName" (E.string name)

        InitRoomRequest roomId ->
            tagged "InitRoom" (E.string roomId)

        LeaveRoomRequest roomId ->
            tagged "LeaveRoom" (E.string roomId)

        SwapSeatsRequest swap ->
            tagged "SwapSeats" (encodeSwap swap)

        GameActionRequest action ->
            tagged "GameAction" (GameAction.encode action)

        ResumeRequest resume_ ->
            tagged "Resume" (encodeResume resume_)


encodeSwap : Swap -> E.Value
encodeSwap swap =
    E.object
        [ ( "roomCode", E.string swap.roomCode )
        , ( "seat", E.int swap.seat )
        , ( "otherSeat", E.int swap.otherSeat )
        ]


encodeResume : Resume -> E.Value
encodeResume resume_ =
    E.object
        [ ( "token", E.string resume_.token )
        , ( "tabId", E.string resume_.tabId )
        , ( "reconnect", E.bool resume_.reconnect )
        ]


tagged : String -> E.Value -> E.Value
tagged type_ payload =
    E.object [ ( "type", E.string type_ ), ( "payload", payload ) ]


sendRequest : Request -> Cmd msg
sendRequest =
    encodeRequest >> E.encode 0 >> sendMessage


sendGameAction : GameAction -> Cmd msg
sendGameAction =
    GameActionRequest >> sendRequest
