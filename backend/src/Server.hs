{-# LANGUAGE OverloadedStrings #-}

-- Server and ServerState should be generic, not tied to this specific game.
-- Here's the vision:
-- - You have a ServerState GameState, which holds the lobby/room operations/room state access
-- - The Server takes a "safe" reducer for GameState, ie GameState -> GameAction -> Either String GameState
-- - Server forwards all game actions to the reducer, updating the mVar for the room if Right

module Server (app) where

import Control.Concurrent (MVar, modifyMVar_)
import Control.Exception (Handler (..), IOException, catches, finally, handle, throwIO)
import Control.Monad (forever)
import Data.Aeson
import qualified Data.Text as T
import Data.UUID as UUID
import Data.UUID.V4 as UUID
import GameAction
import GameState
import Network.HTTP.Types ()
import Network.Wai
import Network.Wai.Application.Static
import Network.Wai.Handler.WebSockets
import Network.WebSockets
import Player
import ServerState
import SocketRequest
import SocketResponse
import System.Random
import Token
import WaiAppStatic.Types (unsafeToPiece)

-- TODO: why do i have to fix action and state here?!
-- app :: (ToJSON s, ToJSON a, FromJSON a, Show a, Show s) => MVar (ServerStateWS Connection s) -> (s -> a -> Either String s) -> ([ConnId] -> s) -> Application
app :: MVar (ServerStateWS Connection GameState) -> (GameState -> ConnId -> GameAction -> Either String GameState) -> (StdGen -> [ConnId] -> Either String GameState) -> Application
app stateM roomStateReducer roomStateInitializer = websocketsOr defaultConnectionOptions wsApp backupApp
  where
    wsApp :: ServerApp
    wsApp pending_conn = do
      putStrLn "got a pending connection!"
      conn <- acceptRequest pending_conn
      socketId <- UUID.toString <$> UUID.nextRandom
      secret <- newToken
      let client = (socketId, conn)
      modifyMVar_ stateM $ \state -> do
        let connected = connect client state
        return connected {serverState = registerSession secret socketId (serverState connected)}
      -- TODO: why do i have to fix the inner SocketResponse a here?
      mapM_
        (reply client)
        [IdentifyConnection socketId :: SocketResponse GameState, SessionToken secret]
      flip finally (leave socketId) . handle ignoreClientLeaving $
        withPingThread conn 30 (return ()) $
          forever $ do
            msg <- receiveData conn
            case (decode msg :: Maybe (SocketRequest GameAction)) of
              Just socketRequest -> do
                print socketRequest
                modifyMVar_ stateM $ \state -> do
                  stdGen <- newStdGen
                  let (updated, outputs) = handleRequest roomStateReducer roomStateInitializer stdGen socketId socketRequest state
                  mapM_ (uncurry reply) outputs
                  return updated
              Nothing -> do
                -- The message itself is not logged: it may hold a token.
                putStrLn $ "Failed to parse message from " ++ socketId
                reply client (ErrorResponse "Failed to parse message." :: SocketResponse GameState)

    -- Every connection ends with the client leaving, so that is not a failure of
    -- the handler. Anything else still propagates.
    ignoreClientLeaving :: ConnectionException -> IO ()
    ignoreClientLeaving e = case e of
      CloseRequest _ _ -> return ()
      ConnectionClosed -> return ()
      _ -> throwIO e

    -- A socket can close before its handler has noticed. Failing to send to it
    -- must not end the sender's handler or lose the sender's change.
    reply :: ToJSON r => Client Connection -> r -> IO ()
    reply (socketId, conn) response =
      sendTextData conn (encode response)
        `catches` [ Handler (\e -> dropped (e :: ConnectionException)),
                    Handler (\e -> dropped (e :: IOException))
                  ]
      where
        dropped e = putStrLn $ "Could not send to " ++ socketId ++ ": " ++ show e

    leave socketId = do
      modifyMVar_ stateM (return . disconnect socketId)
      putStrLn $ "Client " ++ socketId ++ " disconnected."

    staticAppSettings = (defaultWebAppSettings "frontend/build") {ssIndices = [unsafeToPiece "index.html"]}

    backupApp :: Application
    backupApp = staticApp staticAppSettings
