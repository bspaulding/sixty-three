{-# LANGUAGE OverloadedStrings #-}

-- | End to end tests of the websocket server, using the same `app` that the
-- executable runs, so that per-request effects in Server are covered.
module ServerSpec (spec) where

import Control.Concurrent (newMVar)
import Control.Monad (replicateM)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import GameAction
import Network.Wai.Handler.Warp (Port, testWithApplication)
import qualified Network.WebSockets as WS
import Server
import ServerState
import SixtyThree (initializer, reducerSafeConns)
import SocketRequest
import System.Random
import System.Timeout (timeout)
import Test.Hspec

-- | Runs the action against a freshly started server on a free port. The global
-- generator is seeded so that runs are repeatable.
withServer :: (Port -> IO a) -> IO a
withServer action = do
  setStdGen (mkStdGen 1)
  stateM <- newMVar newServerStateWS
  testWithApplication (pure (app stateM reducerSafeConns initializer)) action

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

spec :: Spec
spec = describe "app" $ do
  it "gives each new room a different id" $
    withServer $ \port ->
      withClient port $ \first ->
        withClient port $ \second -> do
          firstRoom <- createRoom first
          secondRoom <- createRoom second
          secondRoom `shouldNotBe` firstRoom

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
