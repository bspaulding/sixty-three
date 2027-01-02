{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | End to end tests of the websocket server, using the same `app` that the
-- executable runs, so that per-request effects in Server are covered.
module ServerSpec (spec) where

import Control.Concurrent (MVar, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Exception (Handler (..), IOException, SomeException, catch, catches, throwIO, try)
import Control.Monad (replicateM, replicateM_, void)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import GHC.Clock (getMonotonicTimeNSec)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map as Map
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Text as T
import GameAction
import GameState (GameState)
import Player
import Network.Wai (Application)
import Outbox (Outbox)
import Network.Wai.Handler.Warp (Port, testWithApplication, withApplication)
import qualified Network.WebSockets as WS
import Server
import ServerState
import Run (sixtyThree)
import SocketRequest
import System.Random
import System.Timeout (timeout)
import Test.Hspec
import Token

-- | Runs the action against a freshly started server on a free port. The global
-- generator is seeded so that runs are repeatable.
withServer :: (Port -> IO a) -> IO a
withServer action = do
  server <- newApp
  testWithApplication (pure server) action

newApp :: IO Application
newApp = newAppWith (afterDelay (CpuDelay 0))

newAppWith :: CpuSchedule -> IO Application
newAppWith schedule = snd <$> newServer schedule noNotices

-- | Never gets round to saying that anyone has gone.
noNotices :: NoticeSchedule
noNotices = NoticeSchedule (const (pure ()))

newServer :: CpuSchedule -> NoticeSchedule -> IO (MVar (ServerStateWS (Outbox WS.Message) GameState), Application)
newServer = newServerKeeping patient

-- | More than any client which is reading falls behind by.
roomy :: QueueLimit
roomy = QueueLimit 256

-- | Long enough that no client is given up on during a test.
patient :: KeepAlive
patient = KeepAlive 30 90

-- | Short enough to wait for. The library counts in whole seconds.
impatient :: KeepAlive
impatient = KeepAlive 1 3

newServerKeeping :: KeepAlive -> CpuSchedule -> NoticeSchedule -> IO (MVar (ServerStateWS (Outbox WS.Message) GameState), Application)
newServerKeeping = newServerWith roomy

newServerWith :: QueueLimit -> KeepAlive -> CpuSchedule -> NoticeSchedule -> IO (MVar (ServerStateWS (Outbox WS.Message) GameState), Application)
newServerWith limit keepAlive cpu notices = do
  setStdGen (mkStdGen 1)
  stateM <- newMVar newServerStateWS
  pure (stateM, app cpu notices keepAlive limit stateM sixtyThree)

-- | A server whose notices of dropped connections wait for the test to send
-- them.
withHeldNotices :: (Port -> IO (IO ()) -> IO a) -> IO a
withHeldNotices action = do
  notices <- newChan
  (_, server) <- newServer (afterDelay (CpuDelay 0)) (NoticeSchedule (writeChan notices))
  let next = timeout 5000000 (readChan notices) >>= maybe (fail "no drop was noticed") pure
  testWithApplication (pure server) $ \port -> action port next

-- | Ada and Grace, with identities, in a room. The action gets the room, what
-- Grace needs to come back, and both connections.
withPair :: Port -> (String -> (String, Token) -> WS.Connection -> WS.Connection -> IO a) -> IO a
withPair port action =
  withClient port $ \ada ->
    withClient port $ \grace -> do
      (graceId, token) <- greeting grace
      room <- createRoom ada
      joinRoom room grace
      _ <- receiveType "PlayerJoinedRoom" ada
      _ <- receiveType "SeatsChanged" ada
      _ <- receiveType "SeatsChanged" grace
      action room (graceId, Token token) ada grace

disconnectedIn :: WS.Connection -> IO [String]
disconnectedIn conn = receiveType "ConnectionsChanged" conn >>= requireField "disconnected"

-- | A server whose CPU turns wait for the test to take them, so that no test
-- depends on how long anything takes.
data Held = Held
  { heldPort :: Port,
    heldState :: MVar (ServerStateWS (Outbox WS.Message) GameState),
    -- | The turns asked for and not yet taken, oldest first.
    heldTurns :: Chan (IO ()),
    heldCount :: IORef Int
  }

withHeldTurns :: (Held -> IO a) -> IO a
withHeldTurns action = do
  turns <- newChan
  asked <- newIORef 0
  (stateM, server) <-
    newServer
      (CpuSchedule $ \turn -> atomicModifyIORef' asked (\n -> (n + 1, ())) >> writeChan turns turn)
      noNotices
  testWithApplication (pure server) $ \port -> action (Held port stateM turns asked)

nextTurn :: Held -> IO (IO ())
nextTurn held =
  timeout 5000000 (readChan (heldTurns held))
    >>= maybe (fail "no CPU turn was asked for") pure

-- | Waits until the server is done with everything the connection has sent, and
-- expects to have been sent nothing else meanwhile.
nothingBefore :: WS.Connection -> IO ()
nothingBefore conn = do
  send conn (SetPlayerName "Ada")
  nextType conn `shouldReturn` Just "PlayerNameChanged"

nextType :: WS.Connection -> IO (Maybe String)
nextType conn =
  timeout 5000000 (WS.receiveData conn)
    >>= maybe (fail "timed out waiting for a message") (either fail (pure . field "type") . eitherDecode)

-- | One person playing three CPUs, who has just passed, so that the CPU in the
-- next seat is to bid. The action gets the room, the connection, and the turns
-- asked for on the deal and on the pass.
afterPassing :: Held -> (String -> WS.Connection -> IO () -> IO () -> IO a) -> IO a
afterPassing held action =
  withClient (heldPort held) $ \conn -> do
    room <- createRoom conn
    _ <- dealHands room conn
    dealt <- nextTurn held
    send conn (GameAction BidPass)
    _ <- receiveType "State" conn
    passed <- nextTurn held
    action room conn dealt passed

-- | The seat to move in the next state sent.
nextInControl :: WS.Connection -> IO Player
nextInControl conn =
  receiveType "State" conn >>= requireField "payload" >>= requireField "playerInControl"

-- | How long the action took, in microseconds.
timed :: IO a -> IO (Integer, a)
timed action = do
  before <- getMonotonicTimeNSec
  result <- action
  after <- getMonotonicTimeNSec
  pure (fromIntegral (after - before) `div` 1000, result)

-- | Connects a client, has it create a room and then leave in the given way,
-- and reports the exception that ended its connection handler, if any.
handlerFailureAfter :: (WS.Connection -> IO ()) -> IO (Maybe String)
handlerFailureAfter leave =
  newApp >>= \server ->
    handlerFailureIn server $ \port awaitEnd -> do
      withClient port $ \conn -> createRoom conn >> leave conn
      awaitEnd

-- | Runs the action against the server, and reports the exception that ended
-- the first connection handler to end. The action says when to wait for that.
handlerFailureIn :: Application -> (Port -> IO (Maybe String) -> IO (Maybe String)) -> IO (Maybe String)
handlerFailureIn server action = do
  ended <- newEmptyMVar
  let observed request respond = do
        result <- try (server request respond)
        putMVar ended (either (Just . showException) (const Nothing) result)
        either throwIO pure result
  withApplication (pure observed) $ \port ->
    action port $
      timeout 10000000 (takeMVar ended)
        >>= maybe (fail "timed out waiting for the handler to end") pure
  where
    showException :: SomeException -> String
    showException = show

-- | Reads what is left on the socket, and says whether it then turns out to
-- have been closed.
closedByServer :: WS.Connection -> IO Bool
closedByServer conn = isJust <$> timeout 5000000 (drain `catches` closed)
  where
    drain = WS.receiveDataMessage conn >> drain
    -- Only these, so that running out of time is not taken for being closed.
    closed =
      [ Handler (\(_ :: WS.ConnectionException) -> pure ()),
        Handler (\(_ :: IOException) -> pure ())
      ]

-- | Says goodbye with a close frame and waits for the server to answer it.
closeCleanly :: WS.Connection -> IO ()
closeCleanly conn = do
  WS.sendClose conn (T.pack "bye")
  drain `catch` \e -> case e of
    WS.CloseRequest _ _ -> pure ()
    _ -> throwIO e
  where
    drain = WS.receiveDataMessage conn >> drain

withClient :: Port -> (WS.Connection -> IO a) -> IO a
withClient port = WS.runClient "127.0.0.1" port "/"

-- | Far more than the sockets between a server and a client can hold, so that
-- whatever is sent to one that is not reading has to wait.
largeName :: String
largeName = replicate (256 * 1024) 'a'

-- | Each change is told to the whole room, and the next is only asked for once
-- the last has come back.
renameRepeatedly :: Int -> WS.Connection -> IO ()
renameRepeatedly times conn =
  replicateM_ times $ do
    send conn (SetPlayerName largeName)
    void (receiveType "PlayerNameChanged" conn)

-- | Renames until told that someone has gone, and says who.
renameUntilDisconnected :: Int -> WS.Connection -> IO [String]
renameUntilDisconnected 0 _ = fail "nobody was disconnected"
renameUntilDisconnected times conn = do
  send conn (SetPlayerName largeName)
  message <- timeout 5000000 (WS.receiveData conn) >>= maybe (fail "timed out waiting for a message") (either fail pure . eitherDecode)
  case field "type" message :: Maybe String of
    Just "ConnectionsChanged" -> requireField "disconnected" message
    _ -> renameUntilDisconnected (times - 1) conn

closeRequest :: WS.ConnectionException -> Bool
closeRequest e = case e of
  WS.CloseRequest _ _ -> True
  _ -> False

isPong :: Maybe WS.Message -> Bool
isPong message = case message of
  Just (WS.ControlMessage (WS.Pong payload)) -> payload == "there?"
  _ -> False

send :: WS.Connection -> SocketRequest GameAction -> IO ()
send conn = WS.sendTextData conn . encode

field :: FromJSON a => Key -> Value -> Maybe a
field key = parseMaybe (withObject "message" (.: key))

-- | Skips messages until one of the given type arrives, failing rather than
-- hanging if it never does.
receiveType :: String -> WS.Connection -> IO Value
receiveType wanted conn =
  timeout 5000000 loop >>= maybe (fail ("timed out waiting for " ++ wanted)) pure
  where
    loop = do
      message <- WS.receiveData conn >>= either fail pure . eitherDecode
      if field "type" message == Just wanted then pure message else loop

requireField :: FromJSON a => Key -> Value -> IO a
requireField key message =
  maybe (fail ("missing field in " ++ show message)) pure (field key message)

createRoom :: WS.Connection -> IO String
createRoom conn = do
  send conn CreateRoom
  receiveType "JoinedRoom" conn >>= requireField "roomId"

joinRoom :: String -> WS.Connection -> IO ()
joinRoom room conn = do
  send conn (JoinRoom room)
  _ <- receiveType "JoinedRoom" conn
  pure ()

-- | Starts a game in the room and returns the dealt hands.
dealHands :: String -> WS.Connection -> IO Value
dealHands room conn = do
  send conn (InitRoom room)
  receiveType "State" conn >>= requireField "payload" >>= requireField "hands"

-- | The seats whose cards a state message holds, and the seats it counts.
seatsIn :: Value -> IO ([Player], [Player])
seatsIn state = do
  -- Maps keyed by player are sent as lists of pairs.
  hands <- requireField "hands" state :: IO [(Player, Value)]
  sizes <- requireField "handSizes" state :: IO [(Player, Int)]
  pure (map fst hands, map fst sizes)

-- | The only hand a connection should be sent, and a count of every hand.
ownSeatOnly :: String -> Value -> IO ()
ownSeatOnly connId state = do
  seats <- requireField "playersByConnId" state :: IO (Map.Map String Player)
  seatsIn state `shouldReturn` (maybe [] pure (Map.lookup connId seats), [minBound ..])

-- | The connection id and secret token a new connection is sent.
greeting :: WS.Connection -> IO (String, String)
greeting conn = do
  connId <- receiveType "IdentifyConnection" conn >>= requireField "payload"
  token <- receiveType "SessionToken" conn >>= requireField "payload"
  pure (connId, token)

resume :: Token -> String -> Bool -> String -> WS.Connection -> IO Value
resume token tab again expected conn = do
  send conn (Resume (ResumeRequest token tab again))
  message <- receiveType expected conn
  pure (maybe message id (field "payload" message))

-- | A started game of four. The action gets the room, the creator's identity
-- and connection, and the other players.
withGame :: Port -> (String -> (String, Token) -> WS.Connection -> [WS.Connection] -> IO a) -> IO a
withGame port action =
  withClient port $ \creator ->
    withClient port $ \b ->
      withClient port $ \c ->
        withClient port $ \d -> do
          (creatorId, token) <- greeting creator
          room <- createRoom creator
          mapM_ (joinRoom room) [b, c, d]
          _ <- dealHands room creator
          action room (creatorId, Token token) creator [b, c, d]

spec :: Spec
spec = describe "app" $ do
  it "gives each new room a different id" $
    withServer $ \port ->
      withClient port $ \first ->
        withClient port $ \second -> do
          firstRoom <- createRoom first
          secondRoom <- createRoom second
          secondRoom `shouldNotBe` firstRoom

  it "ends normally when a client drops the connection" $
    handlerFailureAfter (const (pure ())) `shouldReturn` Nothing

  -- Closing a socket with something still unread resets it.
  it "ends normally when a client drops the connection with a reply unread" $
    handlerFailureAfter (\conn -> send conn (SetPlayerName "Ada") >> threadDelay 100000)
      `shouldReturn` Nothing

  it "ends normally when a client closes the connection" $
    handlerFailureAfter closeCleanly `shouldReturn` Nothing

  it "sends each connection its own secret token" $
    withServer $ \port ->
      withClient port $ \first ->
        withClient port $ \second -> do
          (firstId, firstToken) <- greeting first
          (_, secondToken) <- greeting second
          secondToken `shouldNotBe` firstToken
          firstToken `shouldNotBe` firstId

  it "sends each connection only its own hand" $
    withServer $ \port ->
      withClient port $ \a ->
        withClient port $ \b ->
          withClient port $ \c ->
            withClient port $ \d ->
              withClient port $ \watcher -> do
                let conns = [a, b, c, d, watcher]
                ids <- mapM (fmap fst . greeting) conns
                room <- createRoom a
                mapM_ (joinRoom room) [b, c, d]
                -- The fifth to join has no seat.
                joinRoom room watcher
                send a (InitRoom room)
                states <- mapM (\conn -> receiveType "State" conn >>= requireField "payload") conns
                mapM_ (uncurry ownSeatOnly) (zip ids states)

  it "sends only the player's own hand when they resume or take over" $
    withServer $ \port ->
      withGame port $ \_ (creatorId, token) creator _ ->
        withClient port $ \newer -> do
          taken <- resume token "tab-2" False "Resumed" newer
          requireField "state" taken >>= ownSeatOnly creatorId
          closeCleanly newer
          closeCleanly creator
          withClient port $ \again -> do
            reloaded <- resume token "tab-2" False "Resumed" again
            requireField "state" reloaded >>= ownSeatOnly creatorId

  it "gives a reloaded player their seat and the game back" $
    withServer $ \port ->
      withGame port $ \room (creatorId, token) creator others -> do
        closeCleanly creator
        withClient port $ \again -> do
          snapshot <- resume token "tab-2" False "Resumed" again
          requireField "connId" snapshot `shouldReturn` creatorId
          requireField "roomId" snapshot `shouldReturn` room
          state <- requireField "state" snapshot :: IO Value
          seats <- requireField "playersByConnId" state :: IO (Map.Map String String)
          Map.member creatorId seats `shouldBe` True
          send again (SetPlayerName "Ada")
          mapM_ (receiveType "PlayerNameChanged") (again : others)

  it "hands the game to the newest tab" $
    withServer $ \port ->
      withGame port $ \room (_, token) creator _ ->
        withClient port $ \newer -> do
          _ <- resume token "tab-2" False "Resumed" newer
          _ <- receiveType "SessionTakenOver" creator
          closeCleanly creator
          -- The tab speaks for the creator, who is still in the room.
          send newer (SetPlayerName "Ada")
          _ <- receiveType "PlayerNameChanged" newer
          withClient port $ \older ->
            void (resume token "tab-1" True "SessionTakenOver" older)

  describe "a dropped connection" $ do
    it "is told to the others only once the pause is over" $
      withHeldNotices $ \port nextNotice ->
        withPair port $ \_ (graceId, _) ada grace -> do
          closeCleanly grace
          notice <- nextNotice
          nothingBefore ada
          notice
          disconnectedIn ada `shouldReturn` [graceId]

    it "is taken back when they return" $
      withHeldNotices $ \port nextNotice ->
        withPair port $ \_ (graceId, token) ada grace -> do
          closeCleanly grace
          nextNotice >>= id
          disconnectedIn ada `shouldReturn` [graceId]
          withClient port $ \again -> do
            _ <- resume token "tab-2" False "Resumed" again
            disconnectedIn again `shouldReturn` []
            disconnectedIn ada `shouldReturn` []

    it "is forgotten if they return within the pause" $
      withHeldNotices $ \port nextNotice ->
        withPair port $ \_ (_, token) ada grace -> do
          closeCleanly grace
          notice <- nextNotice
          withClient port $ \again -> do
            _ <- resume token "tab-2" False "Resumed" again
            notice
            nothingBefore ada

    it "waits out the pause" $ do
      (_, server) <- newServer (afterDelay (CpuDelay 0)) (noticeAfter (NoticeDelay 400000))
      testWithApplication (pure server) $ \port ->
        withPair port $ \_ (graceId, _) ada grace -> do
          -- Timed from before the drop, so a slow machine can only make it
          -- longer.
          (waited, gone) <- timed (closeCleanly grace >> disconnectedIn ada)
          gone `shouldBe` [graceId]
          waited `shouldSatisfy` (>= 400000)

    it "does not hold up other requests while the pause lasts" $ do
      waiting <- newEmptyMVar
      let NoticeSchedule later = noticeAfter (NoticeDelay 60000000)
      (_, server) <-
        newServer (afterDelay (CpuDelay 0)) . NoticeSchedule $ \notice -> later notice >> putMVar waiting ()
      testWithApplication (pure server) $ \port ->
        withPair port $ \_ _ ada grace -> do
          closeCleanly grace
          timeout 5000000 (takeMVar waiting) `shouldReturn` Just ()
          nothingBefore ada

  describe "a client that never reads" $ do
    it "does not stop the others, even while it is still connected" $
      withServer $ \port ->
        withPair port $ \_ _ ada _ -> do
          renameRepeatedly 48 ada
          withClient port $ \joan -> void (createRoom joan)

    -- Patient with pings, so only the queue can be why it is dropped.
    it "is taken to have left once too much waits for it, and can come back" $ do
      (_, server) <- newServerWith (QueueLimit 8) patient (afterDelay (CpuDelay 0)) (noticeAfter (NoticeDelay 0))
      testWithApplication (pure server) $ \port ->
        withPair port $ \_ (graceId, token) ada grace -> do
          renameUntilDisconnected 64 ada `shouldReturn` [graceId]
          withClient port $ \again -> do
            snapshot <- resume token "tab-2" False "Resumed" again
            requireField "connId" snapshot `shouldReturn` graceId
            seats <- requireField "seats" snapshot :: IO [Value]
            mapMaybe (field "connId") seats `shouldContain` [graceId]
          closedByServer grace `shouldReturn` True

  describe "the order of what is sent" $ do
    -- Nothing is read until the close has been sent, so most of the answers
    -- are still waiting when the server comes to it.
    it "answers what was asked before a close, and then the close" $
      withServer $ \port ->
        withClient port $ \conn -> do
          _ <- greeting conn
          replicateM_ 48 (send conn (SetPlayerName largeName))
          WS.sendClose conn (T.pack "bye")
          replicateM 48 (nextType conn) `shouldReturn` replicate 48 (Just "PlayerNameChanged")
          WS.receiveDataMessage conn `shouldThrow` closeRequest

    it "answers a ping" $
      withServer $ \port ->
        withClient port $ \conn -> do
          _ <- greeting conn
          WS.sendPing conn (T.pack "there?")
          timeout 5000000 (WS.receive conn)
            >>= (`shouldSatisfy` isPong)

  describe "a client that stops answering" $ do
    -- A client of this library only answers pings while it is reading, so one
    -- which is not read from is like a phone which has lost its signal.
    it "is taken to have left, keeping its seat, and can come back" $ do
      (_, server) <- newServerKeeping impatient (afterDelay (CpuDelay 0)) (noticeAfter (NoticeDelay 0))
      testWithApplication (pure server) $ \port ->
        withPair port $ \_ (graceId, token) ada grace -> do
          disconnectedIn ada `shouldReturn` [graceId]
          withClient port $ \again -> do
            snapshot <- resume token "tab-2" False "Resumed" again
            requireField "connId" snapshot `shouldReturn` graceId
            seats <- requireField "seats" snapshot :: IO [Value]
            mapMaybe (field "connId") seats `shouldContain` [graceId]
            disconnectedIn ada `shouldReturn` []
          -- The server has closed the socket, which is what makes a client that
          -- is still there after all connect again.
          closedByServer grace `shouldReturn` True

    it "ends its handler normally" $ do
      (_, server) <- newServerKeeping impatient (afterDelay (CpuDelay 0)) noNotices
      handlerFailureIn server (\port awaitEnd -> withClient port $ \conn -> createRoom conn >> awaitEnd)
        `shouldReturn` Nothing

  describe "CPU seats" $ do
    it "play without being asked, sending the person only their own hand" $
      withServer $ \port ->
        withClient port $ \conn -> do
          (connId, _) <- greeting conn
          room <- createRoom conn
          _ <- dealHands room conn
          send conn (GameAction BidPass)
          states <- replicateM 4 (receiveType "State" conn >>= requireField "payload")
          mapM_ (ownSeatOnly connId) states
          mapM (requireField "playerInControl") states
            `shouldReturn` [PlayerTwo, PlayerThree, PlayerFour, PlayerTwo]

    it "wait before moving" $ do
      server <- newAppWith (afterDelay (CpuDelay 400000))
      testWithApplication (pure server) $ \port ->
        withClient port $ \conn -> do
          room <- createRoom conn
          _ <- dealHands room conn
          -- Timed from before the move which the CPU waits after, so a slow
          -- machine can only make it longer.
          (waited, player) <- timed $ do
            send conn (GameAction BidPass)
            _ <- receiveType "State" conn
            nextInControl conn
          player `shouldBe` PlayerThree
          waited `shouldSatisfy` (>= 400000)

    it "do not hold up other requests while they wait" $ do
      server <- newAppWith (afterDelay (CpuDelay 60000000))
      testWithApplication (pure server) $ \port ->
        withClient port $ \conn -> do
          room <- createRoom conn
          _ <- dealHands room conn
          send conn (GameAction BidPass)
          _ <- receiveType "State" conn
          nothingBefore conn

    it "drop a turn that the game has changed under" $
      withHeldTurns $ \held ->
        afterPassing held $ \_ conn _ passed -> do
          -- A late confirmation is accepted, and is sent back as a state.
          send conn (GameAction Confirm)
          nextInControl conn `shouldReturn` PlayerTwo
          confirmed <- nextTurn held
          passed
          nothingBefore conn
          confirmed
          nextInControl conn `shouldReturn` PlayerThree

    it "stop once the room is dropped" $
      withHeldTurns $ \held ->
        afterPassing held $ \room conn _ passed -> do
          asked <- readIORef (heldCount held)
          send conn (LeaveRoom room)
          _ <- receiveType "LeftRoom" conn
          nothingBefore conn
          passed
          -- Nothing is left to play, and nothing more has been asked for.
          readIORef (heldCount held) `shouldReturn` asked
          state <- serverState <$> readMVar (heldState held)
          Map.keys (stateByRoom state) `shouldBe` []

    it "stop once only watchers are left" $
      withHeldTurns $ \held ->
        afterPassing held $ \room conn _ passed ->
          withClient (heldPort held) $ \watcher -> do
            joinRoom room watcher
            _ <- receiveType "State" watcher
            send conn (LeaveRoom room)
            _ <- receiveType "State" watcher
            leftBehind <- nextTurn held
            passed
            leftBehind
            nothingBefore watcher

  it "refuses to restart a game" $
    withServer $ \port ->
      withGame port $ \room _ creator _ -> do
        send creator (InitRoom room)
        receiveType "ErrorResponse" creator
          >>= requireField "payload"
          >>= (`shouldBe` ("This room already has a game." :: String))

  it "rejects an unknown token" $
    withServer $ \port ->
      withClient port $ \conn ->
        void (resume (Token "bad") "tab" False "ResumeRejected" conn)

  it "deals each new game differently" $
    withServer $ \port ->
      withClient port $ \creator ->
        withClient port $ \b ->
          withClient port $ \c ->
            withClient port $ \d -> do
              -- A room holds one game, so each deal needs a new room, which
              -- they can only enter once out of the last.
              let leaveRoom room conn = do
                    send conn (LeaveRoom room)
                    void (receiveType "LeftRoom" conn)
                  dealInNewRoom = do
                    room <- createRoom creator
                    mapM_ (joinRoom room) [b, c, d]
                    hands <- dealHands room creator
                    mapM_ (leaveRoom room) [creator, b, c, d]
                    pure hands
              deals <- replicateM 2 dealInNewRoom
              case deals of
                [firstDeal, secondDeal] -> secondDeal `shouldNotBe` firstDeal
                _ -> expectationFailure "expected two deals"
