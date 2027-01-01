{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Run (run, sixtyThree, cpuDelayFrom) where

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
cpuDelayFrom = maybe (Right (milliseconds 1000)) parse
  where
    milliseconds = CpuDelay . (* 1000)
    parse setting = case readMaybe setting of
      Just number | number >= 0 -> Right (milliseconds number)
      _ -> Left ("CPU_DELAY_MS must be a number of milliseconds, not " ++ show setting)

run :: RIO App ()
run = do
  delay <- liftIO (lookupEnv "CPU_DELAY_MS") >>= either throwString pure . cpuDelayFrom
  logInfo "Running on port 3000"
  initialState <- newMVar newServerStateWS
  liftIO $ runEnv 3000 (app (afterDelay delay) initialState sixtyThree)
