{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Server and ServerState should be generic, not tied to this specific game.
-- Here's the vision:
-- - You have a ServerState GameState, which holds the lobby/room operations/room state access
-- - The Server takes a "safe" reducer for GameState, ie GameState -> GameAction -> Either String GameState
-- - Server forwards all game actions to the reducer, updating the mVar for the room if Right
-- - Each connection in the room is sent its own view of the new state, never the state itself
-- - Each change to a game asks, after a pause, what its CPU seats would do next
-- - A dropped connection is only told to its room if it lasts
-- - A connection which stops answering pings is dropped
-- - Nothing is sent while the state is locked, only queued for its connection

module Server (CpuDelay (..), CpuSchedule (..), KeepAlive (..), NoticeDelay (..), NoticeSchedule (..), QueueLimit (..), afterDelay, noticeAfter, app) where

import Control.Concurrent (MVar, forkIO, modifyMVar_, threadDelay)
import Control.Exception (IOException, finally, handle, throwIO, uninterruptibleMask_)
import Control.Monad (void)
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
import Outbox
import Peer
import ServerState
import SocketRequest
import SocketResponse
import System.IO.Error (ioeGetErrorType)
import System.Random
import Token
import WaiAppStatic.Types (unsafeToPiece)

-- | How long a CPU seat waits before moving, in microseconds, so that people
-- can follow.
newtype CpuDelay = CpuDelay Int
  deriving (Eq, Show)

-- | How a CPU turn is put off until later. The caller is holding the lock, so
-- this must not run the turn itself, or wait for it.
newtype CpuSchedule = CpuSchedule (IO () -> IO ())

-- | Takes each turn after the pause, on a thread of its own.
afterDelay :: CpuDelay -> CpuSchedule
afterDelay (CpuDelay delay) = CpuSchedule (pausedBy delay)

-- | How long a connection must be gone before its room is told, in
-- microseconds, so that a reload or a brief drop goes unremarked.
newtype NoticeDelay = NoticeDelay Int
  deriving (Eq, Show)

-- | How telling a room of a dropped connection is put off. As for CPU turns,
-- the caller is holding the lock.
newtype NoticeSchedule = NoticeSchedule (IO () -> IO ())

-- | Sends each notice after the pause, on a thread of its own.
noticeAfter :: NoticeDelay -> NoticeSchedule
noticeAfter (NoticeDelay delay) = NoticeSchedule (pausedBy delay)

pausedBy :: Int -> IO () -> IO ()
pausedBy delay action = void (forkIO (threadDelay delay >> action))

app :: forall s action view. (ToJSON view, FromJSON action, Show action) => CpuSchedule -> NoticeSchedule -> KeepAlive -> QueueLimit -> MVar (ServerStateWS (Outbox Message) s) -> Game s action view -> Application
app (CpuSchedule later) (NoticeSchedule noticeLater) keepAlive queueLimit stateM game = websocketsOr defaultConnectionOptions wsApp backupApp
  where
    wsApp :: ServerApp
    wsApp pending_conn = do
      putStrLn "got a pending connection!"
      conn <- acceptRequest pending_conn
      socketId <- UUID.toString <$> UUID.nextRandom
      secret <- newToken
      flip finally (leave socketId) . handle ignoreClientLeaving . handle ignoreReset $
        withPeer queueLimit keepAlive socketId conn (serve socketId secret)

    serve :: SocketId -> Token -> Peer -> IO ()
    serve socketId secret (Peer outbox receiveNext) = do
      let client = (socketId, outbox)
      modifyMVar_ stateM $ \state -> do
        let connected = connect client state
        return connected {serverState = registerSession secret socketId (serverState connected)}
      mapM_
        (reply client)
        [IdentifyConnection socketId :: SocketResponse view, SessionToken secret]
      let listen = receiveNext >>= maybe (return ()) (\msg -> heed client msg >> listen)
      listen

    heed client@(socketId, _) msg =
      case (decode msg :: Maybe (SocketRequest action)) of
        Just socketRequest -> do
          -- Cut short, as it is as long as the client cares to make it.
          putStrLn (take 200 (show socketRequest))
          -- Giving up on the client must not stop a change half way,
          -- with some told of it and the state as it was.
          uninterruptibleMask_ . change $ \state -> do
            stdGen <- newStdGen
            return (handleRequest game stdGen socketId socketRequest state)
        Nothing -> do
          -- The message itself is not logged: it may hold a token.
          putStrLn $ "Failed to parse message from " ++ socketId
          reply client (ErrorResponse "Failed to parse message." :: SocketResponse view)

    -- Applies a change while holding the lock, queues what it says to send, and
    -- sets a CPU turn going for each game that it moved on, and a notice for each
    -- connection that it dropped.
    change :: (ServerStateWS (Outbox Message) s -> IO (ServerStateWS (Outbox Message) s, Outputs (Outbox Message) view)) -> IO ()
    change step = modifyMVar_ stateM $ \before -> do
      (after, outputs) <- step before
      mapM_ (uncurry reply) outputs
      mapM_ (uncurry scheduleCpuTurn) (changedGames (serverState before) (serverState after))
      mapM_ (uncurry scheduleNotice) (newDrops (serverState before) (serverState after))
      return after

    -- The turn is not taken if the game has changed by the time it comes.
    scheduleCpuTurn :: RoomId -> Revision -> IO ()
    scheduleCpuTurn room revision = later (change (return . playCpuMove game room revision))

    -- Nothing is sent if the connection is back by the time it comes.
    scheduleNotice :: ConnId -> Drop -> IO ()
    scheduleNotice connId started = noticeLater (change (return . noticeDrop connId started))

    -- Every connection ends with the client leaving, so that is not a failure of
    -- the handler. Anything else still propagates.
    ignoreClientLeaving :: ConnectionException -> IO ()
    ignoreClientLeaving e = case e of
      ConnectionClosed -> return ()
      _ -> throwIO e

    -- A client that goes with a message still unread resets the connection,
    -- which is only another way of leaving.
    ignoreReset :: IOException -> IO ()
    ignoreReset e
      | ioeGetErrorType e == ResourceVanished = return ()
      | otherwise = throwIO e

    -- Only queues, so it is safe while holding the lock.
    reply :: ToJSON r => Client (Outbox Message) -> r -> IO ()
    reply (_, outbox) = say outbox . encode

    leave socketId = do
      change (\state -> return (disconnect socketId state, []))
      putStrLn $ "Client " ++ socketId ++ " disconnected."

    staticAppSettings = (defaultWebAppSettings "frontend/build") {ssIndices = [unsafeToPiece "index.html"]}

    backupApp :: Application
    backupApp = staticApp staticAppSettings
