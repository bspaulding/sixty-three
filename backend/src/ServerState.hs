module ServerState where

import Control.Monad (guard)
import Data.Char (toLower)
import Data.List (find, intercalate, sort)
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

-- | Marks one change to one game. No two changes share a revision, even across
-- rooms which have had the same code.
newtype Revision = Revision Int
  deriving (Eq, Show)

-- | Marks one loss of a socket, so that whatever was put off because of it can
-- tell that it is out of date. No two share a number.
newtype Drop = Drop Int
  deriving (Eq, Show)

-- | How far a connection with no socket has got towards being shown as
-- disconnected. Brief drops are not shown.
data Absence
  = Unnoticed Drop
  | Noticed
  deriving (Eq, Show)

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
    gameSeatCount :: Int,
    -- | Hands one player's place in the game to another connection id.
    gameRenamePlayer :: ConnId -> ConnId -> state -> state,
    -- | What the computer wants to do now for this player, given only what the
    -- player may be told.
    gameCpuMove :: ConnId -> view -> Maybe action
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
    -- | Where each game now stands, for those which wait before acting on it.
    revisions :: Map.Map RoomId Revision,
    lastRevision :: Revision,
    -- | Who gave up a seat in each room's game.
    departures :: Map.Map RoomId [SocketResponse.Departure],
    -- | Where the members of each room sit. One without a seat only watches.
    seatsByRoom :: Map.Map RoomId [Seat],
    sessions :: Map.Map Token Session,
    -- | Connections with no socket, which keep their place until resumed.
    away :: Map.Map ConnId Absence,
    lastDrop :: Drop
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
      revisions = Map.empty,
      lastRevision = Revision 0,
      departures = Map.empty,
      seatsByRoom = Map.empty,
      sessions = Map.empty,
      away = Map.empty,
      lastDrop = Drop 0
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
removeFromRooms connId s = maybe removed emptying (getRoomId connId s)
  where
    emptying roomId = discardIfEmpty roomId (reseat connId roomId removed)
    removed =
      s
        { rooms = Map.map (Prelude.filter (/= connId)) (rooms s),
          roomIdByConnId = Map.delete connId (roomIdByConnId s)
        }

-- | A room that nobody is in any more, not even someone away, can never be
-- seen again.
discardIfEmpty :: RoomId -> ServerState a -> ServerState a
discardIfEmpty roomId s
  | null (getRoomConnIds roomId s) =
      s
        { rooms = Map.delete roomId (rooms s),
          stateByRoom = Map.delete roomId (stateByRoom s),
          revisions = Map.delete roomId (revisions s),
          departures = Map.delete roomId (departures s),
          seatsByRoom = Map.delete roomId (seatsByRoom s)
        }
  | otherwise = s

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
            (markAway connId)
            s {clientsById = Map.delete connId (clientsById s)}
      | otherwise = forget connId s

markAway :: ConnId -> ServerState a -> ServerState a
markAway connId s =
  s {away = Map.insert connId (Unnoticed next) (away s), lastDrop = next}
  where
    next = following (lastDrop s)
    following (Drop number) = Drop (number + 1)

-- | The drops which a change has started.
newDrops :: ServerState a -> ServerState a -> [(ConnId, Drop)]
newDrops before after =
  [ (connId, started)
    | (connId, Unnoticed started) <- Map.toList (away after),
      Map.lookup connId (away before) /= Just (Unnoticed started)
  ]

-- | Tells the room of a dropped connection, unless it has come back since, even
-- if it has then dropped again.
noticeDrop :: ConnId -> Drop -> ServerStateWS conn a -> (ServerStateWS conn a, Outputs conn view)
noticeDrop connId started s
  | Map.lookup connId (away (serverState s)) /= Just (Unnoticed started) = (s, [])
  | otherwise = (s {serverState = noticed}, deliver s told)
  where
    noticed = (serverState s) {away = Map.insert connId Noticed (away (serverState s))}
    told = maybe [] (`connectionsChanged` noticed) (getRoomId connId noticed)

-- | The members of a room who are shown as disconnected.
getDisconnected :: RoomId -> ServerState a -> [ConnId]
getDisconnected roomId s = sort (filter noticed (getRoomConnIds roomId s))
  where
    noticed connId = Map.lookup connId (away s) == Just Noticed

-- | Tells everyone in the room who is disconnected.
connectionsChanged :: RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
connectionsChanged roomId s =
  broadcast (SocketResponse.ConnectionsChanged (getDisconnected roomId s)) roomId s

-- | What one who has just been shown a room is told of its connections. Being
-- there is taken for granted, so there is only something to say if someone is
-- not.
connectionsFor :: ConnId -> RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
connectionsFor connId roomId s =
  [ (connId, SocketResponse.ConnectionsChanged disconnected)
    | let disconnected = getDisconnected roomId s,
      not (null disconnected)
  ]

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
              { away = Map.delete connId (away state),
                sessions = Map.insert token_ (Session connId (Just tab)) (sessions state)
              }
          attached =
            mapServerState
              claim
              cleared {clientsById = Map.insert connId client (clientsById cleared)}
          attachedState = serverState attached
          -- Others only need telling if they were told that it had gone.
          connections room
            | Map.lookup connId (away (serverState cleared)) == Just Noticed = connectionsChanged room attachedState
            | otherwise = connectionsFor connId room attachedState
       in ( attached,
            displaced
              ++ [(client, SocketResponse.Resumed (snapshot view connId attachedState))]
              ++ deliver attached (maybe [] connections (getRoomId connId attachedState))
          )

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
        Right (updated, responses) -> (s {serverState = updated}, deliver s responses)

-- | Addresses responses to sockets. Players who are away have none to send to.
deliver :: ServerStateWS conn a -> [(ConnId, SocketResponse.SocketResponse view)] -> Outputs conn view
deliver s = Maybe.mapMaybe addressed
  where
    addressed (connId, response) =
      (\client -> (client, response)) <$> Map.lookup connId (clientsById s)

-- | The games that a change has moved on, and where each now stands.
changedGames :: ServerState a -> ServerState a -> [(RoomId, Revision)]
changedGames before after = filter moved (Map.toList (revisions after))
  where
    moved (roomId, revision) = Map.lookup roomId (revisions before) /= Just revision

-- | The game after the first move that a CPU seat wants to make and may. The
-- computer does not play a game that no person is seated in.
nextCpuState :: Game a action view -> RoomId -> ServerState a -> Maybe a
nextCpuState game roomId s = do
  state <- getStateInRoom roomId s
  let seats = getSeats roomId s
  guard (not (null (seatedConnIds seats)))
  Maybe.listToMaybe
    [ moved
      | cpu <- cpuConnIds seats,
        Just action <- [gameCpuMove game cpu (gameView game cpu state)],
        Right moved <- [gameReducer game state cpu action]
    ]

-- | Plays one CPU move in the room, unless the game has moved on since it was
-- asked for, or has gone.
playCpuMove :: Game a action view -> RoomId -> Revision -> ServerStateWS conn a -> (ServerStateWS conn a, Outputs conn view)
playCpuMove game roomId revision s = maybe (s, []) apply move
  where
    move = do
      guard (Map.lookup roomId (revisions (serverState s)) == Just revision)
      nextCpuState game roomId (serverState s)
    apply moved =
      let updated = setStateInRoom roomId moved (serverState s)
       in (s {serverState = updated}, deliver s (broadcastState (gameView game) moved roomId updated))

addToRoom :: RoomId -> ConnId -> ServerState a -> ServerState a
addToRoom roomId connId s =
  s
    { rooms = Map.insertWith (++) roomId [connId] (rooms s),
      roomIdByConnId = Map.insert connId roomId (roomIdByConnId s),
      seatsByRoom = Map.adjust sitDown roomId (seatsByRoom s)
    }
  where
    -- Once the game has started the CPUs are playing theirs.
    sitDown seats
      | hasGame roomId s = seats
      | otherwise = takeSeat connId seats

-- | Sets out the seats of a new room, all the computer's.
setSeats :: RoomId -> [Seat] -> ServerState a -> ServerState a
setSeats roomId seats s = s {seatsByRoom = Map.insert roomId seats (seatsByRoom s)}

getSeats :: RoomId -> ServerState a -> [Seat]
getSeats roomId s = Map.findWithDefault [] roomId (seatsByRoom s)

hasGame :: RoomId -> ServerState a -> Bool
hasGame roomId s = Maybe.isJust (getStateInRoom roomId s)

moveClientToRoom :: RoomId -> ConnId -> ServerState a -> ServerState a
moveClientToRoom roomId connId s = addToRoom roomId connId (removeFromLobby connId s)

-- A code stays taken for as long as anything is held under it.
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
setStateInRoom roomId game s =
  s
    { stateByRoom = Map.insert roomId game (stateByRoom s),
      revisions = Map.insert roomId next (revisions s),
      lastRevision = next
    }
  where
    next = following (lastRevision s)
    following (Revision number) = Revision (number + 1)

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

-- | The seats a game is to start with. A person who is seated but disconnected
-- is waited for, so that the computer does not take their place.
seatsToStartWith :: Set.Set ConnId -> (ConnId -> String) -> [Seat] -> Either String [Seat]
seatsToStartWith disconnected nameOf seats =
  case filter (`Set.member` disconnected) (seatedConnIds seats) of
    [] -> Right seats
    missing -> Left ("Cannot start while " ++ listed (map nameOf missing) ++ disconnectedAre missing)
  where
    disconnectedAre [_] = " is disconnected."
    disconnectedAre _ = " are disconnected."

-- | Names as a phrase: "a", "a and b" or "a, b and c".
listed :: [String] -> String
listed [] = ""
listed [only] = only
listed many = intercalate ", " (init many) ++ " and " ++ last many

-- | Leaving is the only way out of a room, so nobody is ever listed in two.
outsideRoom :: ConnId -> ServerState a -> Either String ()
outsideRoom connId s = maybe (Right ()) (Left . inRoomMessage) (getRoomId connId s)
  where
    inRoomMessage roomId = "You are already in room '" ++ roomId ++ "'. Leave it first."

isAloneBeforeGame :: ConnId -> RoomId -> ServerState a -> Bool
isAloneBeforeGame connId roomId s =
  getRoomConnIds roomId s == [connId] && not (hasGame roomId s)

-- | What someone entering a room is told of it. A game already under way is
-- included, so that they are not offered to start one.
welcome :: (ConnId -> a -> view) -> ConnId -> RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
welcome view connId roomId s =
  (connId, SocketResponse.JoinedRoom roomId (getRoomPlayerNames roomId s) (getDepartures roomId s))
    : filter ((== connId) . fst) (seatMessages roomId s)
    ++ [(connId, SocketResponse.State (view connId roomState)) | Just roomState <- [getStateInRoom roomId s]]
    ++ connectionsFor connId roomId s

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
                nextState = moveClientToRoom roomId connId (setSeats roomId (cpuSeats (gameSeatCount game)) s)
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
            | Map.member roomId (rooms s) =
                let nextState = moveClientToRoom roomId connId s
                    msg = SocketResponse.PlayerJoinedRoom connId (playerName connId nextState)
                    -- The joiner's welcome has the seats already.
                    seated = filter ((/= connId) . fst) (seatMessages roomId nextState)
                 in Right (nextState, broadcast msg roomId nextState ++ seated ++ welcome (gameView game) connId roomId nextState)
            | otherwise = Left $ "No room with id '" ++ roomId ++ "' exists."
       in if getRoomId connId s == Just roomId
            -- Asking again for the room one is in, as a double click on Join
            -- does, is answered again and changes nothing.
            then Right (s, welcome (gameView game) connId roomId s)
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
          start seats = begin seats <$> gameInitializer game g (occupantConnIds seats)
          begin seats roomState =
            let nextServerState = setStateInRoom roomId roomState (setSeats roomId seats s)
             in (nextServerState, broadcastState (gameView game) roomState roomId nextServerState)
       in canInitRoom roomId connId s
            >> seatsToStartWith (Map.keysSet (away s)) (`playerName` s) (getSeats roomId s)
            >>= start
    LeaveRoom roomId_ ->
      let roomId = map toLower roomId_
       in if getRoomId connId s == Just roomId
            then Right (leaveRoom game connId roomId s)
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

-- | Takes a connection out of its room for good, keeping its name.
leaveRoom :: Game a action view -> ConnId -> RoomId -> ServerState a -> (ServerState a, [(ConnId, SocketResponse.SocketResponse view)])
leaveRoom game connId roomId s = (remaining, (connId, SocketResponse.LeftRoom) : told)
  where
    removed = removeFromRooms connId s
    handedOver = handOverToCpu game connId roomId s removed
    remaining = addToLobby connId (Maybe.fromMaybe removed (snd <$> handedOver))
    told =
      broadcast (SocketResponse.PlayerLeftRoom connId (getDepartures roomId remaining)) roomId remaining
        ++ seatMessages roomId remaining
        ++ maybe [] (\(state, _) -> broadcastState (gameView game) state roomId remaining) handedOver

-- | Gives the place of a leaver in a game under way to the computer, returning
-- the game as it then stands. There is nothing to do if they were not playing,
-- or if their going emptied the room.
handOverToCpu :: Game a action view -> ConnId -> RoomId -> ServerState a -> ServerState a -> Maybe (a, ServerState a)
handOverToCpu game connId roomId before removed = do
  state <- getStateInRoom roomId removed
  guard (gameHasSeat game connId state)
  number <- seatNumber connId (getSeats roomId before)
  let renamed = gameRenamePlayer game connId (cpuConnId number) state
      departure = SocketResponse.Departure connId (playerName connId before)
  pure (renamed, setStateInRoom roomId renamed (recordDeparture departure roomId removed))

recordDeparture :: SocketResponse.Departure -> RoomId -> ServerState a -> ServerState a
recordDeparture departure roomId s =
  s {departures = Map.insertWith (flip (++)) roomId [departure] (departures s)}

broadcast :: SocketResponse.SocketResponse view -> RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
broadcast msg roomId nextState =
  map (\c -> (c, msg)) (getRoomConnIds roomId nextState)

-- | Sends everyone in the room their own view of the state.
broadcastState :: (ConnId -> a -> view) -> a -> RoomId -> ServerState a -> [(ConnId, SocketResponse.SocketResponse view)]
broadcastState view state roomId s =
  map (\c -> (c, SocketResponse.State (view c state))) (getRoomConnIds roomId s)
