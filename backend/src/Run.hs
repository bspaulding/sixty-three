{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Run (run, sixtyThree) where

import GameAction
import GameState
import Import
import Network.Wai.Handler.Warp (runEnv)
import PlayerView
import Server
import ServerState
import SixtyThree (initializer, reducerSafeConns)
import System.Random (getStdGen)

sixtyThree :: Game GameState GameAction PlayerView
sixtyThree =
  Game
    { gameReducer = reducerSafeConns,
      gameInitializer = initializer,
      gameView = viewFor,
      gameHasSeat = \connId -> isJust . (`getPlayer` connId)
    }

run :: RIO App ()
run = do
  logInfo "Running on port 3000"
  initialState <- newMVar newServerStateWS
  liftIO $ runEnv 3000 (app initialState sixtyThree)
