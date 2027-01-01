{-# LANGUAGE OverloadedStrings #-}

-- | Giving up a seat for good, which only asking to leave does.
module LeaveSpec (spec) where

import qualified Data.Map as Map
import Seat
import ServerState
import SocketRequest
import SocketResponse
import System.Random
import Test.Hspec
import Token

-- | The players of the game.
newtype TestState = TestState [ConnId]
  deriving (Eq, Show)

-- | What a connection is sent: who it is for, and the state.
data TestView = TestView ConnId TestState
  deriving (Eq, Show)

type Server = ServerStateWS () TestState

type Sent = [(Client (), SocketResponse TestView)]

testGame :: Game TestState () TestView
testGame =
  Game
    { gameReducer = \state _ () -> Right state,
      gameInitializer = \_ -> Right . TestState,
      gameView = TestView,
      gameHasSeat = \connId (TestState players) -> connId `elem` players,
      gameRenamePlayer = \old new (TestState players) ->
        TestState [if player == old then new else player | player <- players],
      gameCpuMove = \_ _ -> Nothing,
      gameSeatCount = 4
    }

request :: SocketId -> SocketRequest () -> Server -> (Server, Sent)
request = handleRequest testGame (mkStdGen 1)

sending :: SocketId -> SocketRequest () -> Server -> Server
sending sid r = fst . request sid r

tokenFor :: ConnId -> Token
tokenFor connId = Token ("secret-" ++ connId)

open :: ConnId -> Server -> Server
open connId server = connected {serverState = registerSession (tokenFor connId) connId (serverState connected)}
  where
    connected = connect (connId, ()) server

resumeFrom :: ConnId -> TabId -> Bool -> SocketRequest ()
resumeFrom connId tab again = Resume (ResumeRequest (tokenFor connId) tab again)

to :: SocketId -> Sent -> [SocketResponse TestView]
to sid outputs = [response | ((target, ()), response) <- outputs, target == sid]

room :: RoomId
room = "lcbg"

leaving :: SocketRequest ()
leaving = LeaveRoom room

leaves :: ConnId -> Server -> Server
leaves connId = sending connId leaving

-- | Ada and Grace in a room, before the game starts.
lobbyOfTwo :: Server
lobbyOfTwo =
  sending "grace" (JoinRoom room)
    . sending "ada" CreateRoom
    . sending "grace" (SetPlayerName "Grace")
    . sending "ada" (SetPlayerName "Ada")
    . open "grace"
    . open "ada"
    $ newServerStateWS

-- | Both of them playing against two CPUs, with Joan who joined too late for a seat.
started :: Server
started =
  sending "joan" (JoinRoom room)
    . sending "joan" (SetPlayerName "Joan")
    . open "joan"
    . sending "ada" (InitRoom room)
    $ lobbyOfTwo

ada :: Departure
ada = Departure "ada" "Ada"

grace :: Departure
grace = Departure "grace" "Grace"

roomMembers :: Server -> [ConnId]
roomMembers = getRoomConnIds room . serverState

roomState :: Server -> Maybe TestState
roomState = getStateInRoom room . serverState

resumedSnapshot :: ConnId -> Server -> [Snapshot TestView]
resumedSnapshot connId server =
  [snapshot_ | Resumed snapshot_ <- to "new" outputs]
  where
    outputs = snd (request "new" (resumeFrom connId "tab" False) (open "new" (disconnect connId server)))

spec :: Spec
spec = describe "leaving a room" $ do
  describe "before the game starts" $ do
    let (left, outputs) = request "ada" leaving lobbyOfTwo

    it "removes the leaver and nobody else" $ do
      roomMembers left `shouldBe` ["grace"]
      getRoomId "ada" (serverState left) `shouldBe` Nothing
      lobby (serverState left) `shouldContain` ["ada"]

    it "tells the leaver, and those still there" $ do
      to "ada" outputs `shouldBe` [LeftRoom]
      to "grace" outputs
        `shouldBe` [PlayerLeftRoom "ada" [], SeatsChanged [CpuSeat, PersonSeat "grace", CpuSeat, CpuSeat]]

    it "keeps the leaver's name" $
      playerName "ada" (serverState left) `shouldBe` "Ada"

    it "lets the leaver create or join another room" $ do
      let next = sending "ada" CreateRoom left
      getRoomId "ada" (serverState next) `shouldNotBe` Nothing
      getRoomId "ada" (serverState next) `shouldNotBe` Just room
      roomMembers (sending "ada" (JoinRoom room) left) `shouldBe` ["ada", "grace"]

    it "keeps the leaver out after a reload" $
      map snapshotRoomId (resumedSnapshot "ada" left) `shouldBe` [Nothing]

    it "drops a room that the last person leaves" $ do
      let emptied = leaves "grace" left
      Map.member room (rooms (serverState emptied)) `shouldBe` False
      to "ada" (snd (request "ada" (JoinRoom room) emptied))
        `shouldBe` [ErrorResponse "No room with id 'lcbg' exists."]

  describe "a late joiner without a seat" $ do
    let (left, outputs) = request "joan" leaving started

    it "is removed, changing nothing in the game" $ do
      to "joan" outputs `shouldBe` [LeftRoom]
      to "ada" outputs `shouldBe` [PlayerLeftRoom "joan" []]
      roomState left `shouldBe` roomState started

  describe "a seated player, mid game" $ do
    let (left, outputs) = request "ada" leaving started
        after = TestState ["cpu-1", "grace", "cpu-3", "cpu-4"]

    it "hands their seat to a CPU" $ do
      roomState left `shouldBe` Just after
      getSeats room (serverState left) `shouldBe` [CpuSeat, PersonSeat "grace", CpuSeat, CpuSeat]

    it "tells the others who left, and sends them the game as it now is" $ do
      to "grace" outputs `shouldBe` [PlayerLeftRoom "ada" [ada], State (TestView "grace" after)]
      to "joan" outputs `shouldBe` [PlayerLeftRoom "ada" [ada], State (TestView "joan" after)]

    it "sends the leaver no state" $
      to "ada" outputs `shouldBe` [LeftRoom]

    it "removes only the leaver" $
      roomMembers left `shouldBe` ["joan", "grace"]

    it "lets the others play on" $
      to "grace" (snd (request "grace" (GameAction ()) left))
        `shouldBe` [State (TestView "grace" after)]

    it "names everyone who has left" $ do
      let (_, again) = request "grace" leaving left
      to "joan" again
        `shouldBe` [ PlayerLeftRoom "grace" [ada, grace],
                     State (TestView "joan" (TestState ["cpu-1", "cpu-2", "cpu-3", "cpu-4"]))
                   ]

    it "sends the leaver nothing more from the room" $ do
      to "ada" (snd (request "grace" (SetPlayerName "G") left)) `shouldBe` []
      to "ada" (snd (request "grace" leaving left)) `shouldBe` []

    it "keeps the name they left under" $ do
      let renamed = sending "ada" (SetPlayerName "Countess") left
      map snapshotDeparted (resumedSnapshot "grace" renamed) `shouldBe` [[ada]]

    it "shows who left to a player who reloads" $ do
      map snapshotRoomId (resumedSnapshot "grace" left) `shouldBe` [Just room]
      map snapshotDeparted (resumedSnapshot "grace" left) `shouldBe` [[ada]]

    it "tells a player who was away who left, once back" $ do
      let next = leaves "ada" (disconnect "grace" started)
      map snapshotDeparted
        [s | Resumed s <- to "new" (snd (request "new" (resumeFrom "grace" "tab" False) (open "new" next)))]
        `shouldBe` [[ada]]

    it "keeps the leaver out after a reload" $ do
      map snapshotRoomId (resumedSnapshot "ada" left) `shouldBe` [Nothing]
      map snapshotState (resumedSnapshot "ada" left) `shouldBe` [Nothing]
      map snapshotDeparted (resumedSnapshot "ada" left) `shouldBe` [[]]

    it "lets the leaver back in only to watch" $ do
      let back = sending "ada" (JoinRoom room) left
      roomState back `shouldBe` Just after
      getSeats room (serverState back) `shouldBe` [CpuSeat, PersonSeat "grace", CpuSeat, CpuSeat]

    it "tells someone who comes to watch afterwards who has left" $ do
      let (_, welcomed) = request "ada" (JoinRoom room) left
      [gone | JoinedRoom _ _ gone <- to "ada" welcomed] `shouldBe` [[ada]]

    it "cannot be restarted" $
      to "grace" (snd (request "grace" (InitRoom room) left))
        `shouldBe` [ErrorResponse "This room already has a game."]

  it "never gives up a seat on a disconnect" $ do
    let gone = disconnect "ada" started
    roomState gone `shouldBe` roomState started
    getSeats room (serverState gone) `shouldBe` getSeats room (serverState started)
    departures (serverState gone) `shouldBe` Map.empty

  describe "once everyone has left a game" $ do
    let emptied = leaves "joan" (leaves "grace" (leaves "ada" started))

    it "drops the room" $ do
      Map.member room (rooms (serverState emptied)) `shouldBe` False
      roomState emptied `shouldBe` Nothing
      Map.member room (departures (serverState emptied)) `shouldBe` False

  it "keeps the game of a room whose players are only away" $ do
    let gone = disconnect "joan" (disconnect "grace" (disconnect "ada" started))
    roomState gone `shouldBe` roomState started
    roomMembers gone `shouldBe` roomMembers started

  it "refuses to leave a room the connection is not in" $ do
    let (next, outputs) = request "ada" (LeaveRoom "zzzz") started
    outputs `shouldBe` [(("ada", ()), ErrorResponse "You are not in that room.")]
    roomMembers next `shouldBe` roomMembers started

  it "ignores a tab that another has replaced" $ do
    let taken = sending "new" (resumeFrom "ada" "newer" False) (open "new" started)
    let (next, outputs) = request "ada" leaving taken
    outputs `shouldBe` []
    roomMembers next `shouldBe` roomMembers started

  it "lets the newer tab leave, for the older one too" $ do
    let taken = sending "new" (resumeFrom "ada" "newer" False) (open "new" started)
    let left = sending "new" leaving taken
    let back = sending "again" (resumeFrom "ada" "older" False) (open "again" left)
    getRoomId "ada" (serverState back) `shouldBe` Nothing
