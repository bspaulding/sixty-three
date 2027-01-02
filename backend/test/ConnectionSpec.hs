-- | Telling a room who has lost their connection, once a drop has lasted.
module ConnectionSpec (spec) where

import Run (keepAliveFrom, noticeDelayFrom)
import Server (KeepAlive (..), NoticeDelay (..))
import ServerState
import SocketRequest
import SocketResponse
import System.Random
import Test.Hspec
import Token

-- | A game which nothing happens in.
data TestState = TestState
  deriving (Eq, Show)

type Server = ServerStateWS () TestState

type Sent = [(Client (), SocketResponse ())]

testGame :: Game TestState () ()
testGame =
  Game
    { gameReducer = \state _ () -> Right state,
      gameInitializer = \_ _ -> Right TestState,
      gameView = \_ _ -> (),
      gameHasSeat = \_ _ -> True,
      gameSeatCount = 4,
      gameRenamePlayer = \_ _ state -> state,
      gameCpuMove = \_ _ -> Nothing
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

room :: RoomId
room = "lcbg"

-- | Ada and Grace in a room.
together :: Server
together = sending "grace" (JoinRoom room) (sending "ada" CreateRoom (open "grace" (open "ada" newServerStateWS)))

to :: SocketId -> Sent -> [SocketResponse ()]
to sid outputs = [response | ((target, ()), response) <- outputs, target == sid]

-- | Only what is said about connections.
connectionsTo :: SocketId -> Sent -> [SocketResponse ()]
connectionsTo sid outputs = [response | response@(ConnectionsChanged _) <- to sid outputs]

-- | Disconnects, returning the drops which that started.
dropping :: ConnId -> Server -> (Server, [(ConnId, Drop)])
dropping connId server = (after, newDrops (serverState server) (serverState after))
  where
    after = disconnect connId server

notice :: ConnId -> Drop -> Server -> (Server, Sent)
notice = noticeDrop

-- | Disconnects and lets the pause run out.
gone :: ConnId -> Server -> Server
gone connId server = foldl (\s (who, started) -> fst (notice who started s)) after drops
  where
    (after, drops) = dropping connId server

resume :: ConnId -> TabId -> Server -> (Server, Sent)
resume connId tab server = request "new" (Resume (ResumeRequest (tokenFor connId) tab False)) (open "new" server)

spec :: Spec
spec = do
  describe "a dropped connection" $ do
    let (dropped, drops) = dropping "grace" together

    it "starts one drop, for the one who went" $
      map fst drops `shouldBe` ["grace"]

    it "is told to the room once the pause is over" $ do
      let outputs = concatMap (\(who, started) -> snd (notice who started dropped)) drops
      connectionsTo "ada" outputs `shouldBe` [ConnectionsChanged ["grace"]]
      connectionsTo "grace" outputs `shouldBe` []

    it "is told only once" $ do
      let noticed = gone "grace" together
      concatMap (\(who, started) -> snd (notice who started noticed)) drops `shouldBe` []

    it "is not told if they came back within the pause" $ do
      let back = fst (resume "grace" "tab" dropped)
      concatMap (\(who, started) -> snd (notice who started back)) drops `shouldBe` []

    it "is not told by the timer of an earlier drop" $ do
      let back = fst (resume "grace" "tab" dropped)
          -- The new socket stands in for the old one.
          (again, later) = dropping "new" back
      concatMap (\(who, started) -> snd (notice who started again)) drops `shouldBe` []
      concatMap (\(who, started) -> connectionsTo "ada" (snd (notice who started again))) later
        `shouldBe` [ConnectionsChanged ["grace"]]

    it "lists everyone who has gone" $ do
      let three = sending "joan" (JoinRoom room) (open "joan" together)
          (both, later) = dropping "joan" (gone "grace" three)
      concatMap (\(who, started) -> connectionsTo "ada" (snd (notice who started both))) later
        `shouldBe` [ConnectionsChanged ["grace", "joan"]]

  describe "coming back" $ do
    it "clears it for the whole room, after the screen is restored" $ do
      let outputs = snd (resume "grace" "tab" (gone "grace" together))
      connectionsTo "ada" outputs `shouldBe` [ConnectionsChanged []]
      drop 1 (to "new" outputs) `shouldBe` [ConnectionsChanged []]

    it "says nothing if nobody had been told" $ do
      let outputs = snd (resume "grace" "tab" (disconnect "grace" together))
      connectionsTo "ada" outputs `shouldBe` []
      connectionsTo "new" outputs `shouldBe` []

    it "tells the one returning who else is gone" $ do
      let outputs = snd (resume "ada" "tab" (disconnect "ada" (gone "grace" together)))
      drop 1 (to "new" outputs) `shouldBe` [ConnectionsChanged ["grace"]]

  describe "a newer tab taking over" $
    it "is not a drop, and is told who is gone" $ do
      let three = sending "joan" (JoinRoom room) (open "joan" together)
          before = gone "joan" three
          (taken, outputs) = resume "grace" "tab-2" before
      newDrops (serverState before) (serverState (disconnect "grace" taken)) `shouldBe` []
      connectionsTo "new" outputs `shouldBe` [ConnectionsChanged ["joan"]]
      connectionsTo "ada" outputs `shouldBe` []

  describe "someone who comes later" $ do
    it "is told who is gone" $ do
      let outputs = snd (request "joan" (JoinRoom room) (open "joan" (gone "grace" together)))
      connectionsTo "joan" outputs `shouldBe` [ConnectionsChanged ["grace"]]

    it "is told nothing when everyone is there" $
      connectionsTo "joan" (snd (request "joan" (JoinRoom room) (open "joan" together)))
        `shouldBe` []

  describe "leaving" $
    it "is not a drop" $
      newDrops (serverState together) (serverState (sending "grace" (LeaveRoom room) together))
        `shouldBe` []

  describe "the pause before saying so" $ do
    it "is three seconds unless set" $
      noticeDelayFrom Nothing `shouldBe` Right (NoticeDelay 3000000)

    it "is set in milliseconds" $
      noticeDelayFrom (Just "250") `shouldBe` Right (NoticeDelay 250000)

    it "must be a whole number of milliseconds, and not negative" $
      map (either (const "refused") show . noticeDelayFrom . Just) ["-1", "soon", ""]
        `shouldBe` replicate 3 "refused"

  describe "how long a silent client is kept" $ do
    it "is fifteen seconds, pinging every five, unless set" $
      keepAliveFrom Nothing Nothing `shouldBe` Right (KeepAlive 5 15)

    it "is set in seconds" $
      keepAliveFrom (Just "2") (Just "7") `shouldBe` Right (KeepAlive 2 7)

    it "must be whole and positive, and longer than the time between pings" $
      map
        (either (const "refused") show . uncurry keepAliveFrom)
        [ (Just "0", Nothing),
          (Just "-1", Nothing),
          (Nothing, Just "soon"),
          (Nothing, Just "1.5"),
          (Just "10", Just "10"),
          (Nothing, Just "4")
        ]
        `shouldBe` replicate 6 "refused"
