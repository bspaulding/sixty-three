{-# LANGUAGE ScopedTypeVariables #-}

-- | The far end of one websocket. Everything written to it, including what the
-- protocol calls for, goes through one outbox, so that only one thread writes
-- and nobody else waits for it.
module Peer (KeepAlive (..), Peer (..), say, withPeer) where

import Control.Concurrent (MVar, newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (race_)
import Control.Exception (Handler (..), IOException, catches)
import Control.Monad (forever, void)
import qualified Data.ByteString.Lazy as BL
import Network.WebSockets
import Outbox
import System.Timeout (timeout)

-- | How a socket which has gone without closing is found out, as when a phone
-- loses its signal. It is pinged every so often, and given up on if no answer
-- has come for `pongSeconds`, which must be the longer of the two.
data KeepAlive = KeepAlive
  { pingSeconds :: Int,
    pongSeconds :: Int
  }
  deriving (Eq, Show)

data Peer = Peer
  { peerOutbox :: Outbox Message,
    -- | The next message, or nothing once the other end has closed the socket.
    -- Answers to pings are only seen while this is waiting.
    peerReceive :: IO (Maybe BL.ByteString)
  }

-- | Queues a text message. It never blocks.
say :: Outbox Message -> BL.ByteString -> IO ()
say outbox text = post outbox (DataMessage False False False (Text text Nothing))

-- | Serves a connection until the action ends, the other end stops answering,
-- or it falls so far behind that its outbox overflows. The name is only for the
-- log.
withPeer :: QueueLimit -> KeepAlive -> String -> Connection -> (Peer -> IO ()) -> IO ()
withPeer limit keepAlive name conn serve =
  withOutbox limit write connected
    >>= maybe (putStrLn ("Giving up on " ++ name ++ ": too much is waiting to be sent.")) pure
  where
    connected outbox = do
      answered <- newEmptyMVar
      race_ (pinging keepAlive outbox) $
        race_ (silence keepAlive answered) $
          serve (Peer outbox (receiving conn answered outbox))

    -- A socket can close before its handler has noticed. Failing to send to it
    -- is left for the reader to find out.
    write message =
      send conn message
        `catches` [ Handler (\(e :: ConnectionException) -> failed e),
                    Handler (\(e :: IOException) -> failed e)
                  ]
    failed e = putStrLn ("Could not send to " ++ name ++ ": " ++ show e)

-- | Answers control messages as `receiveData` would, but through the outbox.
receiving :: Connection -> MVar () -> Outbox Message -> IO (Maybe BL.ByteString)
receiving conn answered outbox = next
  where
    next =
      receive conn >>= \message -> case message of
        DataMessage _ _ _ content -> pure (Just (fromDataMessage content))
        ControlMessage (Ping payload) -> post outbox (ControlMessage (Pong payload)) >> next
        ControlMessage (Pong _) -> tryPutMVar answered () >> next
        -- The socket must not be shut until the close has been answered, which
        -- comes after everything said before it.
        ControlMessage (Close _ _) -> post outbox message >> flush outbox >> pure Nothing

pinging :: KeepAlive -> Outbox Message -> IO ()
pinging keepAlive outbox = forever $ do
  threadDelay (microseconds (pingSeconds keepAlive))
  post outbox (ControlMessage (Ping BL.empty))

-- | Returns once no answer has come for too long.
silence :: KeepAlive -> MVar () -> IO ()
silence keepAlive answered = heard
  where
    heard =
      timeout (microseconds (pongSeconds keepAlive)) (takeMVar answered)
        >>= maybe (pure ()) (const (void heard))

microseconds :: Int -> Int
microseconds = (* 1000000)
