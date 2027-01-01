{-# LANGUAGE OverloadedStrings #-}

-- | End to end tests of the websocket server, using the same `app` that the
-- executable runs, so that per-request effects in Server are covered.
module ServerSpec (spec) where

import Control.Concurrent (newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (SomeException, catch, throwIO, try)
import Control.Monad (replicateM, void)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.Map as Map
import qualified Data.Text as T
import GameAction
import Network.Wai (Application)
import Network.Wai.Handler.Warp (Port, testWithApplication, withApplication)
import qualified Network.WebSockets as WS
import Server
import ServerState
import SixtyThree (initializer, reducerSafeConns)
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
newApp = do
  setStdGen (mkStdGen 1)
  stateM <- newMVar newServerStateWS
  pure (app stateM reducerSafeConns initializer)

-- | Connects a client, has it create a room and then leave in the given way,
-- and reports the exception that ended its connection handler, if any.
handlerFailureAfter :: (WS.Connection -> IO ()) -> IO (Maybe String)
handlerFailureAfter leave = do
  server <- newApp
  ended <- newEmptyMVar
  let observed request respond = do
        result <- try (server request respond)
        putMVar ended (either (Just . showException) (const Nothing) result)
        either throwIO pure result
  withApplication (pure observed) $ \port -> do
    withClient port $ \conn -> createRoom conn >> leave conn
    timeout 5000000 (takeMVar ended)
      >>= maybe (fail "timed out waiting for the handler to end") pure
  where
    showException :: SomeException -> String
    showException = show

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
          _ <- dealHands room newer
          withClient port $ \older ->
            void (resume token "tab-1" True "SessionTakenOver" older)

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
              room <- createRoom creator
              mapM_ (joinRoom room) [b, c, d]
              deals <- replicateM 2 (dealHands room creator)
              case deals of
                [firstDeal, secondDeal] -> secondDeal `shouldNotBe` firstDeal
                _ -> expectationFailure "expected two deals"
