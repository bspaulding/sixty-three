{-# LANGUAGE OverloadedStrings #-}

-- | The server playing the seats which no person holds.
module CpuTurnSpec (spec) where

import Data.List (unfoldr)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import GameState
import PlayerView
import Run (cpuDelayFrom, sixtyThree)
import Seat
import Server (CpuDelay (..))
import ServerState
import SocketRequest
import SocketResponse
import System.Random
import Test.Hspec

-- | The moves made so far, and who made each.
newtype TestState = TestState [(ConnId, Int)]
  deriving (Eq, Show)

-- | What a connection may be told: who it is for, and how many moves there were.
data TestView = TestView ConnId Int
  deriving (Eq, Show)

type Server = ServerStateWS () TestState

-- | CPUs want to move until three moves have been made. The second seat's moves
-- are refused, and the action records the view it was chosen from.
testGame :: Game TestState Int TestView
testGame =
  Game
    { gameReducer = \(TestState made) connId seen ->
        if connId == "cpu-2" then Left "no" else Right (TestState ((connId, seen) : made)),
      gameInitializer = \_ _ -> Right (TestState []),
      gameView = \connId (TestState made) -> TestView connId (length made),
      gameHasSeat = \_ _ -> True,
      gameSeatCount = 4,
      gameRenamePlayer = \_ _ state -> state,
      gameCpuMove = \connId (TestView seenBy made) ->
        if connId == seenBy && made < 3 then Just made else Nothing
    }

request :: SocketId -> SocketRequest Int -> Server -> Server
request sid r = fst . handleRequest testGame (mkStdGen 1) sid r

room :: RoomId
room = "lcbg"

lobbyOfOne :: Server
lobbyOfOne = request "ada" CreateRoom (connect ("ada", ()) newServerStateWS)

started :: Server
started = request "ada" (InitRoom room) lobbyOfOne

revisionOf :: Server -> Revision
revisionOf server = Map.findWithDefault (Revision 0) room (revisions (serverState server))

turn :: Server -> (Server, [(Client (), SocketResponse TestView)])
turn server = playCpuMove testGame room (revisionOf server) server

made :: Server -> Maybe TestState
made = getStateInRoom room . serverState

-- | Each step of a game of one person, who decides as a CPU would, and three
-- CPUs.
onePersonAndCpus :: [ServerStateWS () GameState]
onePersonAndCpus = take 5000 (unfoldr (fmap (\next -> (next, next)) . advance) begun)
  where
    send sid r = fst . handleRequest sixtyThree (mkStdGen 7) sid r
    lobbied = send "ada" CreateRoom (connect ("ada", ()) newServerStateWS)
    code = fromMaybe "" (getRoomId "ada" (serverState lobbied))
    begun = send "ada" (InitRoom code) lobbied
    advance server = listToMaybe (personMoves server ++ cpuMoves server)
    personMoves server =
      [ send "ada" (GameAction action) server
        | Just state <- [getStateInRoom code (serverState server)],
          Just action <- [gameCpuMove sixtyThree "ada" (viewFor "ada" state)]
      ]
    cpuMoves server =
      [ next
        | Just revision <- [Map.lookup code (revisions (serverState server))],
          let (next, outputs) = playCpuMove sixtyThree code revision server,
          not (null outputs)
      ]

spec :: Spec
spec = do
  describe "a CPU turn" $ do
    let (after, outputs) = turn started

    it "makes one move, chosen from that CPU's own view, passing over a refused one" $
      made after `shouldBe` Just (TestState [("cpu-3", 0)])

    it "sends the people in the room their views" $
      outputs `shouldBe` [(("ada", ()), State (TestView "ada" 1))]

    it "moves the game on, so that another turn is wanted" $
      changedGames (serverState started) (serverState after)
        `shouldBe` [(room, revisionOf after)]

    it "is not wanted when nothing in the game changed" $
      changedGames (serverState started) (serverState (request "ada" (SetPlayerName "Ada") started))
        `shouldBe` []

    it "is wanted when the game starts" $
      changedGames (serverState lobbyOfOne) (serverState started)
        `shouldBe` [(room, revisionOf started)]

    it "does nothing if the game has moved on since it was asked for" $ do
      let later = request "ada" (GameAction 9) started
          (unchanged, sent) = playCpuMove testGame room (revisionOf started) later
      made unchanged `shouldBe` made later
      sent `shouldBe` []

    it "does nothing once the room has been dropped" $ do
      let dropped = request "ada" (LeaveRoom room) started
          (unchanged, sent) = playCpuMove testGame room (revisionOf started) dropped
      serverState unchanged `shouldBe` serverState dropped
      sent `shouldBe` []

    it "is not taken by a game made later in a room with the same code" $ do
      let again = request "ada" (InitRoom room) (request "ada" CreateRoom (request "ada" (LeaveRoom room) started))
      made again `shouldBe` Just (TestState [])
      revisionOf again `shouldNotBe` revisionOf started

    it "is not taken when no person holds a seat" $ do
      let watched = started {serverState = setSeats room (cpuSeats 4) (serverState started)}
      made (fst (turn watched)) `shouldBe` Just (TestState [])

  describe "one person against three CPUs" $
    it "plays a game to the end, and agrees to play again" $ do
      let states = concatMap (Map.elems . stateByRoom . serverState) onePersonAndCpus
          fromTheWin = dropWhile (not . isJust . summaryWinner . summarize) states
      null fromTheWin `shouldBe` False
      any (null . previousRounds) fromTheWin `shouldBe` True

  describe "the CPU delay" $ do
    it "is a second unless set" $
      cpuDelayFrom Nothing `shouldBe` Right (CpuDelay 1000000)

    it "is set in milliseconds" $ do
      cpuDelayFrom (Just "0") `shouldBe` Right (CpuDelay 0)
      cpuDelayFrom (Just "250") `shouldBe` Right (CpuDelay 250000)

    it "must be a whole number of milliseconds, and not negative" $
      map (either (const "refused") show . cpuDelayFrom . Just) ["-1", "soon", "1.5", ""]
        `shouldBe` replicate 4 "refused"
