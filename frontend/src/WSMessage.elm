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
    | JoinedRoomResponse RoomId (Dict.Dict ConnId String)
    | PlayerNameChanged ConnId String
    | State GameState.GameState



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
            D.map2 JoinedRoomResponse
                (D.field "roomId" D.string)
                (D.field "playerNamesById" (D.dict D.string))

        "PlayerNameChanged" ->
            D.map2 PlayerNameChanged (D.field "connId" D.string) (D.field "name" D.string)

        "State" ->
            D.map State (D.field "payload" GameState.decode)

        _ ->
            D.fail <| "Unknown message type '" ++ type_ ++ "'"


type Request
    = CreateRoomRequest
    | JoinRoomRequest RoomId
    | SetPlayerNameRequest String
    | InitRoomRequest RoomId
    | GameActionRequest GameAction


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

        GameActionRequest action ->
            tagged "GameAction" (GameAction.encode action)


tagged : String -> E.Value -> E.Value
tagged type_ payload =
    E.object [ ( "type", E.string type_ ), ( "payload", payload ) ]


sendRequest : Request -> Cmd msg
sendRequest =
    encodeRequest >> E.encode 0 >> sendMessage


createRoom : Cmd msg
createRoom =
    sendRequest CreateRoomRequest


joinRoom : RoomId -> Cmd msg
joinRoom =
    JoinRoomRequest >> sendRequest


setPlayerName : String -> Cmd msg
setPlayerName =
    SetPlayerNameRequest >> sendRequest


initRoom : RoomId -> Cmd msg
initRoom =
    InitRoomRequest >> sendRequest


sendGameAction : GameAction -> Cmd msg
sendGameAction =
    GameActionRequest >> sendRequest
