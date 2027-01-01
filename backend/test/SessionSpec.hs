{-# LANGUAGE OverloadedStrings #-}

-- | Rejoining a game: a secret token lets a new socket take over the
-- connection id of an old one.
module SessionSpec (spec) where

import Data.List (isInfixOf)
import qualified Data.Map as Map
import Seat
import ServerState
import SocketRequest
import SocketResponse
import System.Random
import Test.Hspec
import Token

data TestState = TestState [ConnId]
  deriving (Eq, Show)

-- | What a connection is sent: who it is for, and the state.
data TestView = TestView ConnId TestState
  deriving (Eq, Show)

type Server = ServerStateWS () TestState

type Sent = [(Client (), SocketResponse TestView)]

testReducer :: TestState -> ConnId -> () -> Either String TestState
testReducer s _ () = Right s

testInitializer :: StdGen -> [ConnId] -> Either String TestState
testInitializer _ = Right . TestState

request :: SocketId -> SocketRequest () -> Server -> (Server, Sent)
request = handleRequest testGame (mkStdGen 1)
  where
    testGame = Game testReducer testInitializer TestView (\_ _ -> True) 4 (\_ _ s -> s) (\_ _ -> Nothing)

sending :: SocketId -> SocketRequest () -> Server -> Server
sending sid r = fst . request sid r

tokenFor :: ConnId -> Token
tokenFor connId = Token ("secret-" ++ connId)

open :: ConnId -> Server -> Server
open connId = onState (registerSession (tokenFor connId) connId) . connect (connId, ())
  where
    onState f server = server {serverState = f (serverState server)}

resumeFrom :: ConnId -> TabId -> Bool -> SocketRequest ()
resumeFrom connId tab again = Resume (ResumeRequest (tokenFor connId) tab again)

-- | Ada and Grace in a room, before the game starts.
lobbyOfTwo :: Server
lobbyOfTwo =
  sending "grace" (JoinRoom roomId)
    . sending "ada" CreateRoom
    . sending "grace" (SetPlayerName "Grace")
    . sending "ada" (SetPlayerName "Ada")
    . open "grace"
    . open "ada"
    $ newServerStateWS
  where
    roomId = "lcbg"

started :: Server
started = sending "ada" (InitRoom "lcbg") lobbyOfTwo

bothNames :: Map.Map ConnId String
bothNames = Map.fromList [("ada", "Ada"), ("grace", "Grace")]

to :: SocketId -> Sent -> [SocketResponse TestView]
to sid outputs = [response | ((target, ()), response) <- outputs, target == sid]

spec :: Spec
spec = describe "sessions" $ do
  let reloaded = open "new" (disconnect "ada" started)

  it "keeps a disconnected player's place in their room" $ do
    let left = disconnect "ada" lobbyOfTwo
    Map.keys (clientsById left) `shouldBe` ["grace"]
    getRoomConnIds "lcbg" (serverState left)
      `shouldBe` getRoomConnIds "lcbg" (serverState lobbyOfTwo)

  it "reattaches the socket to the old connection id" $ do
    let (resumed, outputs) = request "new" (resumeFrom "ada" "tab" False) reloaded
    Map.lookup "ada" (clientsById resumed) `shouldBe` Just ("new", ())
    attachedConnId "new" resumed `shouldBe` Just "ada"
    Map.keys (clientsById resumed) `shouldBe` ["ada", "grace"]
    to "new" outputs
      `shouldBe` [ Resumed
                     Snapshot
                       { snapshotConnId = "ada",
                         snapshotRoomId = Just "lcbg",
                         snapshotPlayerNames = bothNames,
                         snapshotState = TestView "ada" <$> getStateInRoom "lcbg" (serverState started),
                         snapshotDeparted = [],
                         snapshotSeats = [PersonSeat "ada", PersonSeat "grace", CpuSeat, CpuSeat]
                       }
                 ]

  it "forgets the connection that the socket had before resuming" $ do
    let resumed = sending "new" (resumeFrom "ada" "tab" False) reloaded
    lobby (serverState resumed) `shouldNotContain` ["new"]
    snd (request "other" (resumeFrom "new" "tab" False) (open "other" resumed))
      `shouldBe` [(("other", ()), ResumeRejected)]

  it "includes the names of players who are away" $ do
    let away = open "new" (disconnect "grace" (disconnect "ada" lobbyOfTwo))
    let outputs = snd (request "new" (resumeFrom "ada" "tab" False) away)
    [snapshotPlayerNames s | Resumed s <- to "new" outputs] `shouldBe` [bothNames]

  it "resumes a named player who is not in a room" $ do
    let named = sending "ada" (SetPlayerName "Ada") (open "ada" newServerStateWS)
    let outputs = snd (request "new" (resumeFrom "ada" "tab" False) (open "new" (disconnect "ada" named)))
    to "new" outputs
      `shouldBe` [Resumed (Snapshot "ada" Nothing (Map.fromList [("ada", "Ada")]) Nothing [] [])]

  it "forgets a visitor who leaves with nothing to come back to" $ do
    let gone = open "new" (disconnect "ada" (open "ada" newServerStateWS))
    snd (request "new" (resumeFrom "ada" "tab" False) gone)
      `shouldBe` [(("new", ()), ResumeRejected)]
    Map.size (sessions (serverState gone)) `shouldBe` 1

  it "rejects an unknown token and leaves the new connection as it was" $ do
    let (next, outputs) = request "new" (Resume (ResumeRequest (Token "bad") "tab" False)) reloaded
    outputs `shouldBe` [(("new", ()), ResumeRejected)]
    attachedConnId "new" next `shouldBe` Just "new"

  it "does not start without a seated player who is away" $ do
    let outputs = snd (request "grace" (InitRoom "lcbg") (disconnect "ada" lobbyOfTwo))
    to "grace" outputs `shouldBe` [ErrorResponse "Cannot start while Ada is disconnected."]

  it "does not change the seating order when a player rejoins" $ do
    let resumed = sending "new" (resumeFrom "ada" "tab" False) (open "new" (disconnect "ada" lobbyOfTwo))
    getRoomConnIds "lcbg" (serverState resumed)
      `shouldBe` getRoomConnIds "lcbg" (serverState lobbyOfTwo)
    let outputs = snd (request "new" (InitRoom "lcbg") resumed)
    to "new" outputs `shouldBe` [State (TestView "ada" (TestState ["ada", "grace", "cpu-3", "cpu-4"]))]

  it "counts a rejoined player as still in their room" $ do
    let resumed = sending "new" (resumeFrom "ada" "tab" False) reloaded
    let (next, outputs) = request "new" CreateRoom resumed
    outputs `shouldBe` [(("new", ()), ErrorResponse "You are already in room 'lcbg'. Leave it first.")]
    serverState next `shouldBe` serverState resumed

  describe "when the old socket is still open" $ do
    let (taken, outputs) = request "new" (resumeFrom "ada" "newer" False) (open "new" started)

    it "tells the old socket that the game was opened elsewhere" $
      to "ada" outputs `shouldBe` [SessionTakenOver]

    it "keeps the resumed player when the old socket closes" $
      Map.lookup "ada" (clientsById (disconnect "ada" taken)) `shouldBe` Just ("new", ())

    it "ignores requests from the old socket" $ do
      let (next, ignored) = request "ada" (SetPlayerName "Imposter") taken
      ignored `shouldBe` []
      playerName "ada" (serverState next) `shouldBe` "Ada"

    it "does not let the old tab take the seat back by reconnecting" $ do
      let back = open "older" (disconnect "ada" taken)
      let (next, refused) = request "older" (resumeFrom "ada" "older-tab" True) back
      refused `shouldBe` [(("older", ()), SessionTakenOver)]
      attachedConnId "new" next `shouldBe` Just "ada"

    it "lets the newest tab reconnect" $ do
      let back = open "newest" (disconnect "new" taken)
      let next = sending "newest" (resumeFrom "ada" "newer" True) back
      attachedConnId "newest" next `shouldBe` Just "ada"

    it "lets the old tab take over again when it is reloaded" $ do
      let next = sending "again" (resumeFrom "ada" "reloaded" False) (open "again" taken)
      attachedConnId "again" next `shouldBe` Just "ada"

  it "lets a tab reconnect before the server has seen its socket drop" $ do
    let next = sending "new" (resumeFrom "ada" "tab" True) (open "new" started)
    attachedConnId "new" next `shouldBe` Just "ada"

  it "sends room messages only to connected players" $ do
    let outputs = snd (request "grace" (SetPlayerName "G") (disconnect "ada" lobbyOfTwo))
    map (fst . fst) outputs `shouldBe` ["grace"]

  describe "tokens" $ do
    it "never appear when requests, responses or server state are shown" $ do
      let shown =
            show (resumeFrom "ada" "tab" False)
              ++ show (SessionToken (tokenFor "ada") :: SocketResponse TestView)
              ++ show (serverState started)
      ("secret-" `isInfixOf` shown) `shouldBe` False

    it "are long and different each time" $ do
      Token first <- newToken
      Token second <- newToken
      length first `shouldBe` 64
      first `shouldNotBe` second
