{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Run (run, sixtyThree, cpuDelayFrom, noticeDelayFrom) where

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

run :: RIO App ()
run = do
  delay <- setting "CPU_DELAY_MS" cpuDelayFrom
  notice <- setting "DISCONNECT_NOTICE_MS" noticeDelayFrom
  logInfo "Running on port 3000"
  initialState <- newMVar newServerStateWS
  liftIO $ runEnv 3000 (app (afterDelay delay) (noticeAfter notice) initialState sixtyThree)
  where
    setting variable parse = liftIO (lookupEnv variable) >>= either throwString pure . parse
