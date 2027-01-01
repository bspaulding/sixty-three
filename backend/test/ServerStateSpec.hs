module ServerStateSpec (spec) where

import qualified Data.Map as Map
import Seat
import ServerState
import SocketRequest
import SocketResponse
import System.Random
import Test.Hspec
import Util

data TestAction = Update | MakeError

data TestState = TestState {s :: String, connIds :: [ConnId]}
  deriving (Eq, Show)

testInitializer :: StdGen -> [ConnId] -> Either String TestState
testInitializer g connIds =
  if null connIds
    then Left "nobody in the room yet!"
    else Right $ initialRoomState connIds

initialRoomState :: [ConnId] -> TestState
initialRoomState connIds = TestState {s = "initial", connIds = connIds}

testReducer :: TestState -> ConnId -> TestAction -> Either String TestState
testReducer s connId a =
  case a of
    Update -> Right s {s = "updated"}
    MakeError -> Left "oops"

-- | What a connection is sent: who it is for, and the state.
data TestView = TestView ConnId TestState
  deriving (Eq, Show)

testGame :: Game TestState TestAction TestView
testGame =
  Game
    { gameReducer = testReducer,
      gameInitializer = testInitializer,
      gameView = TestView,
      gameHasSeat = \connId -> elem connId . connIds,
      gameRenamePlayer = \_ _ state -> state,
      gameCpuMove = \_ _ -> Nothing,
      gameSeatCount = 4
    }

-- | A server with the given connections, using () in place of a websocket.
serverWith :: [ConnId] -> ServerStateWS () TestState
serverWith = foldl (\server connId -> connect (connId, ()) server) newServerStateWS

-- | A server holding one room, its seats set out, with nobody in it yet.
seatedRoom :: RoomId -> ServerState a
seatedRoom roomId = setSeats roomId (cpuSeats 4) newServerState

-- | Applies a change to the part of the server that does not hold connections.
onServerState :: (ServerState a -> ServerState a) -> ServerStateWS conn a -> ServerStateWS conn a
onServerState f server = server {serverState = f (serverState server)}

spec :: Spec
spec = do
  describe "connect" $ do
    let server = serverWith ["first", "second"]

    it "registers the client under its connection id" $
      clientsById server
        `shouldBe` Map.fromList [("first", ("first", ())), ("second", ("second", ()))]

    it "puts the connection in the lobby, newest first" $
      lobby (serverState server) `shouldBe` ["second", "first"]

    it "does not put the connection in a room" $ do
      rooms (serverState server) `shouldBe` Map.empty
      getRoomId "first" (serverState server) `shouldBe` Nothing

  describe "removeClient" $ do
    let roomState = initialRoomState ["leaver", "stayer"]
    let server =
          onServerState
            ( setStateInRoom "abcd" roomState
                . moveClientToRoom "abcd" "leaver"
                . moveClientToRoom "abcd" "stayer"
            )
            (serverWith ["leaver", "stayer", "waiting"])
    let removed = removeClient "leaver" server

    it "forgets the client" $
      Map.keys (clientsById removed) `shouldBe` ["stayer", "waiting"]

    it "takes the connection out of its room" $ do
      getRoomConnIds "abcd" (serverState removed) `shouldBe` ["stayer"]
      getRoomId "leaver" (serverState removed) `shouldBe` Nothing
      getRoomId "stayer" (serverState removed) `shouldBe` Just "abcd"

    it "takes a connection out of the lobby" $
      lobby (serverState (removeClient "waiting" server)) `shouldBe` []

    it "drops the room and its game once it is empty" $ do
      let emptied = serverState (removeClient "stayer" (removeClient "leaver" server))
      getStateInRoom "abcd" emptied `shouldBe` Nothing
      Map.member "abcd" (rooms emptied) `shouldBe` False

    it "keeps them while someone is still in it" $
      getStateInRoom "abcd" (serverState (removeClient "leaver" server)) `shouldBe` Just roomState

    it "changes nothing for an unknown connection" $ do
      let unchanged = removeClient "stranger" server
      clientsById unchanged `shouldBe` clientsById server
      serverState unchanged `shouldBe` serverState server

  describe "serverStateReducer" $ do
    let g = mkStdGen 1
    let reducer = serverStateReducer testGame g
    let connId = "abcdefg"
    let roomId = "abcd"

    describe "CreateRoom" $ do
      it "creates a room with a random id" $ do
        let result = reducer newServerState connId SocketRequest.CreateRoom
        let state = fst <$> result
        getRoomId connId <$> state `shouldBe` Right (Just "lcbg")

        let msgs = snd <$> result
        msgs
          `shouldBe` Right
            [ (connId, SocketResponse.JoinedRoom "lcbg" (Map.fromList [(connId, "Unknown")]) []),
              (connId, SocketResponse.SeatsChanged [PersonSeat connId, CpuSeat, CpuSeat, CpuSeat])
            ]

      -- The generator for seed 1 draws "lcbg" first.
      let firstId = fst (makeRoomId g)
      let createdRoomId initialState = getRoomId connId . fst <$> reducer initialState connId SocketRequest.CreateRoom
      let nextId = fst (makeRoomId (snd (makeRoomId g)))

      it "draws again when a room already has the id" $ do
        let initialState = moveClientToRoom firstId "other" newServerState
        createdRoomId initialState `shouldBe` Right (Just nextId)

      it "leaves the existing room untouched when the id is taken" $ do
        let initialState = moveClientToRoom firstId "other" newServerState
        let result = reducer initialState connId SocketRequest.CreateRoom
        getRoomConnIds firstId . fst <$> result `shouldBe` Right ["other"]

      it "does not reuse the id of an emptied room that still has game state" $ do
        let initialState = setStateInRoom firstId (initialRoomState []) newServerState
        createdRoomId initialState `shouldBe` Right (Just nextId)

    describe "JoinRoom" $ do
      let request = SocketRequest.JoinRoom "LCBG"

      it "lower cases all room ids" $ do
        let initialState = moveClientToRoom "lcbg" "creator" newServerState
        let result = reducer initialState connId request
        let state = fst <$> result
        getRoomId connId <$> state `shouldBe` Right (Just "lcbg")

      it "shows a joiner the game the room already has, and nobody else" $ do
        let playing = TestState "updated" ["creator"]
        let initialState = setStateInRoom "lcbg" playing (moveClientToRoom "lcbg" "creator" newServerState)
        let states msgs = [(to, view) | (to, SocketResponse.State view) <- msgs]
        states . snd <$> reducer initialState connId request
          `shouldBe` Right [(connId, TestView connId playing)]

      it "sends a joiner no state before the game has started" $ do
        let initialState = moveClientToRoom "lcbg" "creator" newServerState
        let states msgs = [view | (_, SocketResponse.State view) <- msgs]
        states . snd <$> reducer initialState connId request `shouldBe` Right []

      it "returns error if room does not exist" $ do
        let result = reducer newServerState connId request
        result `shouldBe` Left "No room with id 'lcbg' exists."

    describe "someone already in a room" $ do
      let inRoom =
            moveClientToRoom "wxyz" connId
              . moveClientToRoom "wxyz" "friend"
              $ moveClientToRoom "lcbg" "creator" newServerState
      let refused = Left "You are already in room 'wxyz'. Leave it first."

      it "cannot create another" $
        reducer inRoom connId SocketRequest.CreateRoom `shouldBe` refused

      it "cannot join another" $
        reducer inRoom connId (SocketRequest.JoinRoom "lcbg") `shouldBe` refused

      it "is told they are in a room before being told another does not exist" $
        reducer inRoom connId (SocketRequest.JoinRoom "nope") `shouldBe` refused

      -- A double-clicked Create sends the same request twice.
      let alone = moveClientToRoom "wxyz" connId (seatedRoom "wxyz")
      let seatsOf = SocketResponse.SeatsChanged . getSeats "wxyz"
      let createAgain initialState = reducer initialState connId SocketRequest.CreateRoom

      it "is answered again on creating while alone in a room with no game" $
        createAgain alone
          `shouldBe` Right
            (alone, [(connId, SocketResponse.JoinedRoom "wxyz" (Map.fromList [(connId, "Unknown")]) []), (connId, seatsOf alone)])

      it "cannot create another once their room has a game, even alone" $ do
        let playing = setStateInRoom "wxyz" (TestState "updated" [connId]) alone
        createAgain playing `shouldBe` refused

      -- A double-clicked Join sends the same request twice.
      let both = moveClientToRoom "lcbg" connId (moveClientToRoom "lcbg" "creator" (seatedRoom "lcbg"))
      let joinAgain initialState = reducer initialState connId (SocketRequest.JoinRoom "LCBG")
      let joined = SocketResponse.JoinedRoom "lcbg" (Map.fromList [(connId, "Unknown"), ("creator", "Unknown")]) []

      it "is answered again on joining the room they are in, changing nothing" $
        joinAgain both
          `shouldBe` Right (both, [(connId, joined), (connId, SocketResponse.SeatsChanged (getSeats "lcbg" both))])

      it "is sent the game again on joining the room they are in" $ do
        let playing = TestState "updated" [connId, "creator"]
        let initialState = setStateInRoom "lcbg" playing both
        joinAgain initialState
          `shouldBe` Right
            ( initialState,
              [(connId, joined), (connId, SocketResponse.State (TestView connId playing))]
            )

    describe "SetPlayerName" $ do
      let request = SetPlayerName "Bradley"

      it "sets player name sends echo back if no room yet" $ do
        let result = reducer newServerState connId request
        let state = fst <$> result
        let msgs = snd <$> result
        playerName connId <$> state `shouldBe` Right "Bradley"
        msgs `shouldBe` Right [(connId, SocketResponse.PlayerNameChanged connId "Bradley")]

      it "sets player name and broadcasts to room, if room" $ do
        let initialState = moveClientToRoom roomId connId $ moveClientToRoom roomId "123" newServerState
        let result = reducer initialState connId request
        let state = fst <$> result
        let msgs = snd <$> result
        playerName connId <$> state `shouldBe` Right "Bradley"
        let expectedMsg = SocketResponse.PlayerNameChanged connId "Bradley"
        msgs `shouldBe` Right [(connId, expectedMsg), ("123", expectedMsg)]

    describe "GameAction" $ do
      let roomState = "hello"
      let initialState = setStateInRoom roomId (initialRoomState [connId]) $ moveClientToRoom roomId connId newServerState

      it "updates room state with room reducer" $ do
        let result = reducer initialState connId (GameAction Update)
        let state = fst <$> result
        let expectedState = TestState {s = "updated", connIds = [connId]}
        getStateInRoom roomId <$> state `shouldBe` Right (Just expectedState)
        let msgs = snd <$> result
        msgs `shouldBe` Right [(connId, SocketResponse.State (TestView connId expectedState))]

      it "sends each connection in the room its own view of the state" $ do
        let shared = moveClientToRoom roomId "other" initialState
        let msgs = snd <$> reducer shared connId (GameAction Update)
        let updated = TestState {s = "updated", connIds = [connId]}
        msgs
          `shouldBe` Right
            [ ("other", SocketResponse.State (TestView "other" updated)),
              (connId, SocketResponse.State (TestView connId updated))
            ]

      it "returns any left from room reducer" $ do
        let result = reducer initialState connId (GameAction MakeError)
        result `shouldBe` Left "oops"

    describe "InitRoom" $ do
      it "runs the initializer and updates the room state" $ do
        let initialState = moveClientToRoom roomId connId (seatedRoom roomId)
        let result = reducer initialState connId (InitRoom roomId)
        let expectedState = testInitializer g [connId, "cpu-2", "cpu-3", "cpu-4"]
        (getStateInRoom roomId . fst <$> result) `shouldBe` Just <$> expectedState
        snd <$> result `shouldBe` (\s -> [(connId, SocketResponse.State (TestView connId s))]) <$> expectedState

      let needsTwo =
            testGame
              { gameInitializer = \gen ids ->
                  if "other" `notElem` ids then Left "not enough players" else testInitializer gen ids
              }
      let alone = moveClientToRoom roomId connId (seatedRoom roomId)
      let initWith game state = serverStateReducer game g state connId (InitRoom roomId)

      it "forwards initializer error" $
        initWith needsTwo alone `shouldBe` Left "not enough players"

      it "can be tried again after the initializer fails" $ do
        let joined = moveClientToRoom roomId "other" alone
        (getStateInRoom roomId . fst <$> initWith needsTwo joined)
          `shouldBe` Right (Just (initialRoomState [connId, "other", "cpu-3", "cpu-4"]))

      it "does not restart a game that the room already has" $ do
        let playing = setStateInRoom roomId (TestState "updated" [connId]) alone
        reducer playing connId (InitRoom roomId)
          `shouldBe` Left "This room already has a game."

      it "does not restart a game when the room id is typed in another case" $ do
        let playing = setStateInRoom roomId (TestState "updated" [connId]) alone
        reducer playing connId (InitRoom "ABCD")
          `shouldBe` Left "This room already has a game."

      it "rejects a sender who is not in any room" $ do
        let others = moveClientToRoom roomId "other" newServerState
        reducer others connId (InitRoom roomId)
          `shouldBe` Left "You are not in that room."

      it "rejects a sender who is in a different room" $ do
        let elsewhere = moveClientToRoom "wxyz" connId (moveClientToRoom roomId "other" newServerState)
        reducer elsewhere connId (InitRoom roomId)
          `shouldBe` Left "You are not in that room."
