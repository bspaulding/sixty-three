{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Server and ServerState should be generic, not tied to this specific game.
-- Here's the vision:
-- - You have a ServerState GameState, which holds the lobby/room operations/room state access
-- - The Server takes a "safe" reducer for GameState, ie GameState -> GameAction -> Either String GameState
-- - Server forwards all game actions to the reducer, updating the mVar for the room if Right
-- - Each connection in the room is sent its own view of the new state, never the state itself

module Server (app) where

import Control.Concurrent (MVar, modifyMVar_)
import Control.Exception (Handler (..), IOException, catches, finally, handle, throwIO)
import Control.Monad (forever)
import Data.Aeson
import qualified Data.Text as T
import Data.UUID as UUID
import Data.UUID.V4 as UUID
import GHC.IO.Exception (IOErrorType (ResourceVanished))
import Network.HTTP.Types ()
import Network.Wai
import Network.Wai.Application.Static
import Network.Wai.Handler.WebSockets
import Network.WebSockets
import ServerState
import SocketRequest
import SocketResponse
import System.IO.Error (ioeGetErrorType)
import System.Random
import Token
import WaiAppStatic.Types (unsafeToPiece)

app :: forall s action view. (ToJSON view, FromJSON action, Show action) => MVar (ServerStateWS Connection s) -> Game s action view -> Application
app stateM game = websocketsOr defaultConnectionOptions wsApp backupApp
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
      mapM_
        (reply client)
        [IdentifyConnection socketId :: SocketResponse view, SessionToken secret]
      flip finally (leave socketId) . handle ignoreClientLeaving . handle ignoreReset $
        withPingThread conn 30 (return ()) $
          forever $ do
            msg <- receiveData conn
            case (decode msg :: Maybe (SocketRequest action)) of
              Just socketRequest -> do
                print socketRequest
                modifyMVar_ stateM $ \state -> do
                  stdGen <- newStdGen
                  let (updated, outputs) = handleRequest game stdGen socketId socketRequest state
                  mapM_ (uncurry reply) outputs
                  return updated
              Nothing -> do
                -- The message itself is not logged: it may hold a token.
                putStrLn $ "Failed to parse message from " ++ socketId
                reply client (ErrorResponse "Failed to parse message." :: SocketResponse view)

    -- Every connection ends with the client leaving, so that is not a failure of
    -- the handler. Anything else still propagates.
    ignoreClientLeaving :: ConnectionException -> IO ()
    ignoreClientLeaving e = case e of
      CloseRequest _ _ -> return ()
      ConnectionClosed -> return ()
      _ -> throwIO e

    -- A client that goes with a message still unread resets the connection,
    -- which is only another way of leaving.
    ignoreReset :: IOException -> IO ()
    ignoreReset e
      | ioeGetErrorType e == ResourceVanished = return ()
      | otherwise = throwIO e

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
