module ServerState where

import Data.Char (toLower)
import Data.List (find, intercalate)
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import qualified Network.WebSockets as WS
import Seat
import SocketRequest
import qualified SocketResponse
import System.Random
import Token
import Util

type RoomId = String

type ConnId = String

-- | Identifies one socket for as long as it is open. It is the connection id the
-- socket was first given, which differs from its current one after resuming.
type SocketId = String

type TabId = String

-- | What the server needs to know of the game it hosts.
data Game state action view = Game
  { gameReducer :: state -> ConnId -> action -> Either String state,
    gameInitializer :: StdGen -> [ConnId] -> Either String state,
    -- | What one connection may be told of the state.
    gameView :: ConnId -> state -> view,
    -- | Whether the connection plays in the game, rather than only being in
    -- its room.
    gameHasSeat :: ConnId -> state -> Bool,
    -- | How many seats a room has. The initializer is given their occupants in
    -- seat order.
    gameSeatCount :: Int
  }

-- | A socket. The connection type is a parameter so that tests can use () in
-- place of a real websocket.
type Client conn = (SocketId, conn)

-- | What a token gives access to.
data Session = Session
  { sessionConnId :: ConnId,
    -- | The page that last resumed the session, if any has.
    sessionTab :: Maybe TabId
  }
  deriving (Eq, Show)

data ServerState a = ServerState
  { rooms :: Map.Map RoomId [ConnId],
    roomIdByConnId :: Map.Map ConnId RoomId,
    lobby :: [ConnId],
    names :: Map.Map ConnId String,
    stateByRoom :: Map.Map RoomId a,
    -- | Who gave up a seat in each game that is frozen for it.
    departures :: Map.Map RoomId [SocketResponse.Departure],
    -- | Where the members of each room sit. One without a seat only watches.
    seatsByRoom :: Map.Map RoomId [Seat],
    sessions :: Map.Map Token Session,
    -- | Connections with no socket, which keep their place until resumed.
    away :: Set.Set ConnId
  }
  deriving (Eq, Show)

data ServerStateWS conn a = ServerStateWS
  { clientsById :: Map.Map ConnId (Client conn),
    serverState :: ServerState a
  }

instance Show WS.Connection where
  show conn = "<wsconn>"

newServerStateWS :: ServerStateWS conn a
newServerStateWS =
  ServerStateWS
    { clientsById = Map.empty,
      serverState = newServerState
    }

newServerState :: ServerState a
newServerState =
  ServerState
    { rooms = Map.empty,
      lobby = [],
      names = Map.empty,
      roomIdByConnId = Map.empty,
      stateByRoom = Map.empty,
      departures = Map.empty,
      seatsByRoom = Map.empty,
      sessions = Map.empty,
      away = Set.empty
    }

addClient :: Client conn -> ServerStateWS conn a -> ServerStateWS conn a
addClient client s = s {clientsById = Map.insert (fst client) client (clientsById s)}

mapServerState :: (ServerState a -> ServerState a) -> ServerStateWS conn a -> ServerStateWS conn a
mapServerState f s = s {serverState = f (serverState s)}

addToLobby :: ConnId -> ServerState a -> ServerState a
addToLobby connId s = s {lobby = connId : lobby s}

connect :: Client conn -> ServerStateWS conn a -> ServerStateWS conn a
connect client state =
  addClient
    client
    state
      { serverState = addToLobby (fst client) (serverState state)
      }

removeFromLobby :: ConnId -> ServerState a -> ServerState a
removeFromLobby connId s = s {lobby = Prelude.filter (/= connId) (lobby s)}

removeFromRooms :: ConnId -> ServerState a -> ServerState a
removeFromRooms connId s = maybe removed (\roomId -> reseat connId roomId removed) (getRoomId connId s)
  where
    removed =
      s
        { rooms = Map.map (Prelude.filter (/= connId)) (rooms s),
          roomIdByConnId = Map.delete connId (roomIdByConnId s)
        }

-- | Frees the seat of a connection that has gone. Before the game, whoever has
-- waited longest for a seat gets it.
reseat :: ConnId -> RoomId -> ServerState a -> ServerState a
reseat connId roomId s =
  s {seatsByRoom = Map.adjust (seatWaiting . vacateSeat connId) roomId (seatsByRoom s)}
  where
    -- Members are listed newest first.
    seatWaiting seats
      | hasGame roomId s = seats
      | otherwise = foldr takeSeat seats (getRoomConnIds roomId s)

removeClient :: ConnId -> ServerStateWS conn a -> ServerStateWS conn a
removeClient connId s =
  s
    { clientsById = Map.delete connId (clientsById s),
      serverState = removeFromLobby connId (removeFromRooms connId (serverState s))
    }

registerSession :: Token -> ConnId -> ServerState a -> ServerState a
registerSession token_ connId s =
  s {sessions = Map.insert token_ (Session connId Nothing) (sessions s)}

removeSessions :: ConnId -> ServerState a -> ServerState a
removeSessions connId s =
  s {sessions = Map.filter ((/= connId) . sessionConnId) (sessions s)}

-- | The connection id a socket currently speaks for. There is none once another
-- socket has taken its session over.
attachedConnId :: SocketId -> ServerStateWS conn a -> Maybe ConnId
attachedConnId sid s =
  fst <$> find ((== sid) . fst . snd) (Map.toList (clientsById s))

-- | Removes every trace of a connection that will never be resumed.
forget :: ConnId -> ServerStateWS conn a -> ServerStateWS conn a
forget connId =
  mapServerState (\s -> removeSessions connId s {names = Map.delete connId (names s)})
    . removeClient connId

-- | A connection that never named itself or entered a room has no screen to
-- come back to.
isResumable :: ConnId -> ServerState a -> Bool
isResumable connId s =
  Map.member connId (names s) || Map.member connId (roomIdByConnId s)

-- | Handles a socket closing. A socket that has been taken over changes nothing.
disconnect :: SocketId -> ServerStateWS conn a -> ServerStateWS conn a
disconnect sid s = maybe s leave (attachedConnId sid s)
  where
    leave connId
      | isResumable connId (serverState s) =
          mapServerState
            (\state -> state {away = Set.insert connId (away state)})
            s {clientsById = Map.delete connId (clientsById s)}
      | otherwise = forget connId s

snapshot :: (ConnId -> a -> view) -> ConnId -> ServerState a -> SocketResponse.Snapshot view
snapshot view connId s =
  SocketResponse.Snapshot
    { SocketResponse.snapshotConnId = connId,
      SocketResponse.snapshotRoomId = room,
      SocketResponse.snapshotPlayerNames =
        maybe ownName (`getRoomPlayerNames` s) room,
      SocketResponse.snapshotState = view connId <$> (room >>= (`getStateInRoom` s)),
      SocketResponse.snapshotDeparted = maybe [] (`getDepartures` s) room,
      SocketResponse.snapshotSeats = maybe [] (`getSeats` s) room
    }
  where
    room = getRoomId connId s
    ownName = Map.filterWithKey (\key _ -> key == connId) (names s)

type Outputs conn view = [(Client conn, SocketResponse.SocketResponse view)]

-- | Moves a socket onto the connection that the token was issued to.
resumeSession :: (ConnId -> a -> view) -> Client conn -> ResumeRequest -> ServerStateWS conn a -> (ServerStateWS conn a, Outputs conn view)
resumeSession view client (ResumeRequest token_ tab isReconnect) s =
  case Map.lookup token_ (sessions (serverState s)) of
    Nothing -> (s, [(client, SocketResponse.ResumeRejected)])
    Just session
      | isReconnect && maybe False (/= tab) (sessionTab session) ->
          (s, [(client, SocketResponse.SessionTakenOver)])
      | otherwise -> attach (sessionConnId session)
  where
    attach connId =
      let -- The socket's own connection was only needed until now.
          cleared = case attachedConnId (fst client) s of
            Just current | current /= connId -> forget current s
            _ -> s
          displaced =
            [ (old, SocketResponse.SessionTakenOver)
              | Just old <- [Map.lookup connId (clientsById cleared)],
                fst old /= fst client
            ]
          claim state =
            state
              { away = Set.delete connId (away state),
                sessions = Map.insert token_ (Session connId (Just tab)) (sessions state)
              }
          attached =
            mapServerState
              claim
              cleared {clientsById = Map.insert connId client (clientsById cleared)}
       in (attached, displaced ++ [(client, SocketResponse.Resumed (snapshot view connId (serverState attached)))])

-- | Applies one request from a socket, returning what to send to which sockets.
handleRequest ::
  Game a action view ->
  StdGen ->
  SocketId ->
  SocketRequest action ->
  ServerStateWS conn a ->
  (ServerStateWS conn a, Outputs conn view)
handleRequest game gen sid request s =
  case attachedConnId sid s >>= \connId -> (,) connId <$> Map.lookup connId (clientsById s) of
    -- Taken over: the socket no longer speaks for anyone.
    Nothing -> (s, [])
    Just (connId, client) -> case request of
      Resume resumeRequest -> resumeSession (gameView game) client resumeRequest s
      _ -> case serverStateReducer game gen (serverState s) connId request of
        Left err -> (s, [(client, SocketResponse.ErrorResponse err)])
        Right (updated, responses) -> (s {serverState = updated}, Maybe.mapMaybe deliver responses)
  where
    -- Players who are away have no socket to send to.
    deliver (connId, response) =
      (\client -> (client, response)) <$> Map.lookup connId (clientsById s)

addToRoom :: RoomId -> ConnId -> ServerState a -> ServerState a
addToRoom roomId connId s =
  s
    { rooms = Map.insertWith (++) roomId [connId] (rooms s),
      roomIdByConnId = Map.insert connId roomId (roomIdByConnId s),
      seatsByRoom = Map.adjust (takeSeat connId) roomId (seatsByRoom s)
    }

-- | Sets out the seats of a new room, all free.
setSeats :: RoomId -> [Seat] -> ServerState a -> ServerState a
setSeats roomId seats s = s {seatsByRoom = Map.insert roomId seats (seatsByRoom s)}

getSeats :: RoomId -> ServerState a -> [Seat]
getSeats roomId s = Map.findWithDefault [] roomId (seatsByRoom s)

hasGame :: RoomId -> ServerState a -> Bool
hasGame roomId s = Maybe.isJust (getStateInRoom roomId s)

moveClientToRoom :: RoomId -> ConnId -> ServerState a -> ServerState a
moveClientToRoom roomId connId s = addToRoom roomId connId (removeFromLobby connId s)

-- An emptied room keeps its entry and its game state, and can still be joined,
-- so its id is not free for reuse.
isRoomIdTaken :: RoomId -> ServerState a -> Bool
isRoomIdTaken roomId s = Map.member roomId (rooms s) || Map.member roomId (stateByRoom s)

getRoomId :: ConnId -> ServerState a -> Maybe RoomId
getRoomId connId state = Map.lookup connId (roomIdByConnId state)

getClients :: [ConnId] -> ServerStateWS conn a -> [Client conn]
getClients connIds s = Maybe.mapMaybe (\connId -> Map.lookup connId (clientsById s)) connIds

getRoomConnIds :: RoomId -> ServerState a -> [ConnId]
getRoomConnIds roomId s = Map.findWithDefault [] roomId (rooms s)

getRoomPlayerNames :: RoomId -> ServerState a -> Map.Map ConnId String
getRoomPlayerNames roomId state = Map.fromList $ Prelude.map (\connId -> (connId, playerName connId state)) roomConnIds
  where
    roomConnIds = getRoomConnIds roomId state

setStateInRoom :: RoomId -> a -> ServerState a -> ServerState a
setStateInRoom roomId game s = s {stateByRoom = Map.insert roomId game (stateByRoom s)}

getStateInRoom :: RoomId -> ServerState a -> Maybe a
getStateInRoom roomId s = Map.lookup roomId (stateByRoom s)

updatePlayerName :: ConnId -> String -> ServerState a -> ServerState a
updatePlayerName connId name s = s {names = Map.insert connId name (names s)}

playerName :: ConnId -> ServerState a -> String
playerName connId s = Map.findWithDefault "Unknown" connId (names s)

-- | A game is started by someone in the room, and only once: starting again
-- would deal over a game in progress and wipe its scores. A failed start
-- stores no state, so it can be tried again.
canInitRoom :: RoomId -> ConnId -> ServerState a -> Either String ()
canInitRoom roomId connId s
  | getRoomId connId s /= Just roomId = Left "You are not in that room."
  | Maybe.isJust (getStateInRoom roomId s) = Left "This room already has a game."
  | otherwise = Right ()

-- | Seats may be rearranged by anyone in the room, until the game starts.
canSwapSeats :: RoomId -> ConnId -> ServerState a -> Either String ()
canSwapSeats roomId connId s
  | getRoomId connId s /= Just roomId = Left "You are not in that room."
  | hasGame roomId s = Left "The seats are fixed once the game has started."
  | otherwise = Right ()

-- | Leaving is the only way out of a room, so nobody is ever listed in two.
outsideRoom :: ConnId -> ServerState a -> Either String ()
outsideRoom connId s = maybe (Right ()) (Left . inRoomMessage) (getRoomId connId s)
  where
    inRoomMessage roomId = "You are already in room '" ++ roomId ++ "'. Leave it first."

isAloneBeforeGame :: ConnId -> RoomId -> ServerState a -> Bool
isAloneBeforeGame connId roomId s =
  getRoomConnIds roomId s == [connId] && not (hasGame roomId s)

gameEndedMessage :: RoomId -> String
gameEndedMessage roomId = "The game in room '" ++ roomId ++ "' has ended because a player left."

-- | What someone entering a room is told of it. A game already under way is
-- included, so that they are not offered to start one.
welcome :: (ConnId -> a -> view) -> ConnId -> RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
welcome view connId roomId s =
  (connId, SocketResponse.JoinedRoom roomId (getRoomPlayerNames roomId s))
    : filter ((== connId) . fst) (seatMessages roomId s)
    ++ [(connId, SocketResponse.State (view connId roomState)) | Just roomState <- [getStateInRoom roomId s]]

-- | Tells everyone in the room who sits where. Seats only change before the
-- game, so there is nothing to tell once it has started.
seatMessages :: RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
seatMessages roomId s
  | hasGame roomId s = []
  | otherwise = broadcast (SocketResponse.SeatsChanged (getSeats roomId s)) roomId s

serverStateReducer :: Game a action view -> StdGen -> ServerState a -> ConnId -> SocketRequest action -> Either String (ServerState a, [(ConnId, SocketResponse.SocketResponse view)])
serverStateReducer game g s connId r =
  case r of
    CreateRoom ->
      let createNew =
            let roomId = fst $ makeUnusedRoomId (`isRoomIdTaken` s) g
                nextState = moveClientToRoom roomId connId (setSeats roomId (freeSeats (gameSeatCount game)) s)
             in Right (nextState, welcome (gameView game) connId roomId nextState)
       in case getRoomId connId s of
            -- A double click on Create asks again before anyone else can have
            -- arrived, so it is answered with the room already made.
            Just roomId
              | isAloneBeforeGame connId roomId s -> Right (s, welcome (gameView game) connId roomId s)
            _ -> outsideRoom connId s >> createNew
    JoinRoom roomId_ ->
      let roomId = map toLower roomId_
          joinNew
            | isFrozen roomId s = Left (gameEndedMessage roomId)
            | Map.member roomId (rooms s) =
                let nextState = moveClientToRoom roomId connId s
                    msg = SocketResponse.PlayerJoinedRoom connId (playerName connId nextState)
                    -- The joiner's welcome has the seats already.
                    seated = filter ((/= connId) . fst) (seatMessages roomId nextState)
                 in Right (nextState, broadcast msg roomId nextState ++ seated ++ welcome (gameView game) connId roomId nextState)
            | otherwise = Left $ "No room with id '" ++ roomId ++ "' exists."
          -- Asking again for the room one is in, as a double click on Join
          -- does, is answered again and changes nothing.
          joinAgain
            | isFrozen roomId s = Left (gameEndedMessage roomId)
            | otherwise = Right (s, welcome (gameView game) connId roomId s)
       in if getRoomId connId s == Just roomId
            then joinAgain
            else outsideRoom connId s >> joinNew
    SetPlayerName name ->
      let nextState = updatePlayerName connId name s
          msg = SocketResponse.PlayerNameChanged connId name
          msgs =
            maybe
              [(connId, msg)]
              (\roomId -> broadcast msg roomId nextState)
              (getRoomId connId nextState)
       in Right (nextState, msgs)
    InitRoom roomId_ ->
      let roomId = map toLower roomId_
          present = filter (`Set.notMember` away s) (seatedConnIds (getSeats roomId s))
          start roomState =
            let nextServerState = setStateInRoom roomId roomState s
             in (nextServerState, broadcastState (gameView game) roomState roomId nextServerState)
       in canInitRoom roomId connId s >> (start <$> gameInitializer game g present)
    LeaveRoom roomId_ ->
      let roomId = map toLower roomId_
       in if getRoomId connId s == Just roomId
            then Right (leaveRoom (gameHasSeat game) connId roomId s)
            else Left "You are not in that room."
    SwapSeats (SwapRequest code first second) ->
      let roomId = map toLower code
          swapped seats =
            let nextState = setSeats roomId seats s
             in (nextState, seatMessages roomId nextState)
       in canSwapSeats roomId connId s
            >> maybe (Left "There is no such seat.") (Right . swapped) (swapSeats first second (getSeats roomId s))
    GameAction a ->
      case getRoomId connId s of
        Nothing -> Left "You are not in a room!"
        Just roomId ->
          case getStateInRoom roomId s of
            Nothing -> Left "Room not initialized!"
            Just _ | isFrozen roomId s -> Left (frozenMessage (getDepartures roomId s))
            Just roomState ->
              case gameReducer game roomState connId a of
                Right nextState ->
                  let nextServerState = setStateInRoom roomId nextState s
                      msgs = broadcastState (gameView game) nextState roomId nextServerState
                   in Right (nextServerState, msgs)
                Left err -> Left err
    -- Resuming changes which socket a connection has, so see `resumeSession`.
    Resume _ -> Left "Cannot resume here."

getDepartures :: RoomId -> ServerState a -> [SocketResponse.Departure]
getDepartures roomId s = Map.findWithDefault [] roomId (departures s)

-- | A game that someone has given up their seat in can go no further.
isFrozen :: RoomId -> ServerState a -> Bool
isFrozen roomId s = Map.member roomId (departures s)

frozenMessage :: [SocketResponse.Departure] -> String
frozenMessage gone =
  listed (map SocketResponse.departureName gone) ++ " left the game, so it cannot continue."
  where
    listed [] = "Someone"
    listed [only] = only
    listed many = intercalate ", " (init many) ++ " and " ++ last many

-- | Takes a connection out of its room for good, keeping its name. Only a
-- player of a game under way freezes it.
leaveRoom :: (ConnId -> a -> Bool) -> ConnId -> RoomId -> ServerState a -> (ServerState a, [(ConnId, SocketResponse.SocketResponse view)])
leaveRoom hasSeat connId roomId s = (remaining, (connId, SocketResponse.LeftRoom) : told)
  where
    seated = maybe False (hasSeat connId) (getStateInRoom roomId s)
    recorded = if seated then recordDeparture connId roomId s else s
    remaining = discardIfAbandoned roomId (addToLobby connId (removeFromRooms connId recorded))
    told =
      broadcast (SocketResponse.PlayerLeftRoom connId (getDepartures roomId remaining)) roomId remaining
        ++ seatMessages roomId remaining

recordDeparture :: ConnId -> RoomId -> ServerState a -> ServerState a
recordDeparture connId roomId s =
  s {departures = Map.insertWith (flip (++)) roomId [departure] (departures s)}
  where
    departure = SocketResponse.Departure connId (playerName connId s)

-- | A frozen game that nobody is in any more, not even someone away, can never
-- be seen again.
discardIfAbandoned :: RoomId -> ServerState a -> ServerState a
discardIfAbandoned roomId s
  | isFrozen roomId s && null (getRoomConnIds roomId s) =
      s
        { rooms = Map.delete roomId (rooms s),
          stateByRoom = Map.delete roomId (stateByRoom s),
          departures = Map.delete roomId (departures s),
          seatsByRoom = Map.delete roomId (seatsByRoom s)
        }
  | otherwise = s

broadcast :: SocketResponse.SocketResponse view -> RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
broadcast msg roomId nextState =
  map (\c -> (c, msg)) (getRoomConnIds roomId nextState)

-- | Sends everyone in the room their own view of the state.
broadcastState :: (ConnId -> a -> view) -> a -> RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
broadcastState view state roomId s =
  map (\c -> (c, SocketResponse.State (view c state))) (getRoomConnIds roomId s)
