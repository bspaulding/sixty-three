{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Run (run, sixtyThree, cpuDelayFrom, noticeDelayFrom, keepAliveFrom) where

import CpuPlayer (chooseMove)
import qualified Data.Map as Map
import GameAction
import GameState
import Import
import Network.Wai.Handler.Warp (runEnv)
import PlayerView
import Server
import ServerState
import SixtyThree (initializer, players, reducerSafeConns, renamePlayer)
import System.Environment (lookupEnv)

sixtyThree :: Game GameState GameAction PlayerView
sixtyThree =
  Game
    { gameReducer = reducerSafeConns,
      gameInitializer = initializer,
      gameView = viewFor,
      gameHasSeat = \connId -> isJust . (`getPlayer` connId),
      gameSeatCount = length players,
      gameRenamePlayer = renamePlayer,
      gameCpuMove = cpuMove
    }

-- | The CPU is given the view its seat is sent, and nothing else.
cpuMove :: String -> PlayerView -> Maybe GameAction
cpuMove connId seen =
  Map.lookup connId (viewPlayersByConnId seen) >>= \seat -> chooseMove seat seen

-- | Reads the setting of the CPU players' delay, in milliseconds.
cpuDelayFrom :: Maybe String -> Either String CpuDelay
cpuDelayFrom = fmap CpuDelay . microsecondsFrom "CPU_DELAY_MS" 1000

-- | Reads the setting of how long a drop lasts before it is shown. A page
-- reconnects after a second, so by default it is given a little more.
noticeDelayFrom :: Maybe String -> Either String NoticeDelay
noticeDelayFrom = fmap NoticeDelay . microsecondsFrom "DISCONNECT_NOTICE_MS" 3000

-- | A setting given in milliseconds, or its default.
microsecondsFrom :: String -> Int -> Maybe String -> Either String Int
microsecondsFrom variable fallback = maybe (Right (microseconds fallback)) parse
  where
    microseconds = (* 1000)
    parse setting = case readMaybe setting of
      Just number | number >= 0 -> Right (microseconds number)
      _ -> Left (variable ++ " must be a number of milliseconds, not " ++ show setting)

-- | Reads the settings of how often a client is pinged, and how long it may go
-- without answering, in seconds. The defaults find a lost phone within fifteen
-- seconds, which rides out a short gap in its signal.
keepAliveFrom :: Maybe String -> Maybe String -> Either String KeepAlive
keepAliveFrom pingSetting pongSetting = do
  ping <- secondsFrom "PING_INTERVAL_SECONDS" 5 pingSetting
  pong <- secondsFrom "PONG_TIMEOUT_SECONDS" 15 pongSetting
  if pong > ping
    then Right (KeepAlive ping pong)
    else Left "PONG_TIMEOUT_SECONDS must be longer than PING_INTERVAL_SECONDS"

secondsFrom :: String -> Int -> Maybe String -> Either String Int
secondsFrom variable fallback = maybe (Right fallback) parse
  where
    parse setting = case readMaybe setting of
      Just number | number > 0 -> Right number
      _ -> Left (variable ++ " must be a number of seconds above zero, not " ++ show setting)

-- | How many messages may wait for one client before it is given up on. Far
-- more than one which is keeping up is ever behind by.
queueLimit :: QueueLimit
queueLimit = QueueLimit 256

run :: RIO App ()
run = do
  delay <- setting "CPU_DELAY_MS" cpuDelayFrom
  notice <- setting "DISCONNECT_NOTICE_MS" noticeDelayFrom
  pings <- liftIO (lookupEnv "PING_INTERVAL_SECONDS")
  pongs <- liftIO (lookupEnv "PONG_TIMEOUT_SECONDS")
  keepAlive <- either throwString pure (keepAliveFrom pings pongs)
  logInfo "Running on port 3000"
  initialState <- newMVar newServerStateWS
  liftIO $ runEnv 3000 (app (afterDelay delay) (noticeAfter notice) keepAlive queueLimit initialState sixtyThree)
  where
    setting variable parse = liftIO (lookupEnv variable) >>= either throwString pure . parse
