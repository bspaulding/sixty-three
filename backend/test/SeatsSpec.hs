{-# LANGUAGE OverloadedStrings #-}

-- | Where the people of a room sit, and rearranging that before the game.
module SeatsSpec (spec) where

import qualified Data.Map as Map
import Seat
import ServerState
import SocketRequest
import SocketResponse
import System.Random
import Test.Hspec
import Token

-- | The players of the game, in seat order.
newtype TestState = TestState [ConnId]
  deriving (Eq, Show)

type Server = ServerStateWS () TestState

type Sent = [(Client (), SocketResponse TestState)]

testGame :: Game TestState () TestState
testGame =
  Game
    { gameReducer = \state _ () -> Right state,
      gameInitializer = \_ connIds ->
        if length connIds < 4 then Left "Too few." else Right (TestState connIds),
      gameView = \_ state -> state,
      gameHasSeat = \connId (TestState players) -> connId `elem` players,
      gameRenamePlayer = \old new (TestState players) ->
        TestState [if player == old then new else player | player <- players],
      gameCpuMove = \_ _ -> Nothing,
      gameSeatCount = 4
    }

request :: SocketId -> SocketRequest () -> Server -> (Server, Sent)
request = handleRequest testGame (mkStdGen 1)

sending :: SocketId -> SocketRequest () -> Server -> Server
sending sid r = fst . request sid r

to :: SocketId -> Sent -> [SocketResponse TestState]
to sid outputs = [response | ((target, ()), response) <- outputs, target == sid]

room :: RoomId
room = "lcbg"

tokenFor :: ConnId -> Token
tokenFor connId = Token ("secret-" ++ connId)

open :: ConnId -> Server -> Server
open connId server = connected {serverState = registerSession (tokenFor connId) connId (serverState connected)}
  where
    connected = connect (connId, ()) server

-- | Opens a socket, names it and has it enter the room.
enters :: ConnId -> Server -> Server
enters connId = sending connId (JoinRoom room) . sending connId (SetPlayerName connId) . open connId

-- | A room whose creator is followed in by the others, in order.
roomOf :: [ConnId] -> Server
roomOf [] = newServerStateWS
roomOf (creator : others) =
  foldl (flip enters) (sending creator CreateRoom (sending creator (SetPlayerName creator) (open creator newServerStateWS))) others

four :: Server
four = roomOf ["a", "b", "c", "d"]

seated :: Server -> [Seat]
seated = getSeats room . serverState

person :: ConnId -> Seat
person = PersonSeat

swap :: Int -> Int -> SocketRequest ()
swap x y = SwapSeats (SwapRequest room x y)

resumedSeats :: ConnId -> Server -> [[Seat]]
resumedSeats connId server =
  [snapshotSeats snapshot_ | Resumed snapshot_ <- to "new" outputs]
  where
    outputs = snd (request "new" (Resume (ResumeRequest (tokenFor connId) "tab" False)) (open "new" (disconnect connId server)))

spec :: Spec
spec = describe "seats" $ do
  describe "taking one" $ do
    it "gives a new room four, with the creator in the first and CPUs in the rest" $ do
      let (server, outputs) = request "a" CreateRoom (open "a" newServerStateWS)
      seated server `shouldBe` [person "a", CpuSeat, CpuSeat, CpuSeat]
      to "a" outputs
        `shouldContain` [SeatsChanged [person "a", CpuSeat, CpuSeat, CpuSeat]]

    it "gives each joiner the first CPU's" $
      seated four `shouldBe` map person ["a", "b", "c", "d"]

    it "tells everyone in the room, once each" $ do
      let (_, outputs) = request "c" (JoinRoom room) (open "c" (roomOf ["a", "b"]))
          now = SeatsChanged [person "a", person "b", person "c", CpuSeat]
      map (\sid -> filter (== now) (to sid outputs)) ["a", "b", "c"]
        `shouldBe` [[now], [now], [now]]

    it "gives a fifth none" $
      seated (enters "e" four) `shouldBe` map person ["a", "b", "c", "d"]

    it "takes no second one on joining again" $
      seated (sending "b" (JoinRoom room) (roomOf ["a", "b"]))
        `shouldBe` [person "a", person "b", CpuSeat, CpuSeat]

  describe "leaving before the game" $ do
    let (left, outputs) = request "b" (LeaveRoom room) four
        now = [person "a", CpuSeat, person "c", person "d"]

    it "returns the seat to the CPU and tells those still there" $ do
      seated left `shouldBe` now
      to "a" outputs `shouldContain` [SeatsChanged now]
      to "b" outputs `shouldBe` [LeftRoom]

    it "gives the CPU's seat to the next to join" $
      seated (enters "e" left) `shouldBe` map person ["a", "e", "c", "d"]

    it "gives the seat to whoever has waited longest for one" $
      seated (sending "b" (LeaveRoom room) (enters "f" (enters "e" four)))
        `shouldBe` map person ["a", "e", "c", "d"]

  describe "disconnecting" $ do
    it "keeps the seat" $
      seated (disconnect "b" four) `shouldBe` map person ["a", "b", "c", "d"]

    it "shows the seats again on rejoining" $
      resumedSeats "b" (sending "a" (swap 1 2) four)
        `shouldBe` [map person ["b", "a", "c", "d"]]

  describe "swapping" $ do
    it "exchanges two people, for everyone to see" $ do
      let (server, outputs) = request "d" (swap 2 3) four
          now = map person ["a", "c", "b", "d"]
      seated server `shouldBe` now
      map (`to` outputs) ["a", "b", "c", "d"]
        `shouldBe` replicate 4 [SeatsChanged now]

    it "moves a person to a CPU's seat" $
      seated (sending "a" (swap 1 4) (roomOf ["a", "b"]))
        `shouldBe` [CpuSeat, person "b", CpuSeat, person "a"]

    it "is open to someone without a seat" $
      seated (sending "e" (swap 1 2) (enters "e" four))
        `shouldBe` map person ["b", "a", "c", "d"]

    it "takes the room code in any case" $
      seated (sending "a" (SwapSeats (SwapRequest "LCBG" 1 2)) four)
        `shouldBe` map person ["b", "a", "c", "d"]

    it "refuses a seat that does not exist" $
      mapM_
        ( \r -> do
            let (server, outputs) = request "a" r four
            to "a" outputs `shouldBe` [ErrorResponse "There is no such seat."]
            seated server `shouldBe` seated four
        )
        [swap 0 1, swap 1 5]

    it "refuses someone outside the room" $ do
      let (server, outputs) = request "z" (swap 1 2) (open "z" four)
      to "z" outputs `shouldBe` [ErrorResponse "You are not in that room."]
      seated server `shouldBe` seated four

    it "is refused once the game has started" $ do
      let (server, outputs) = request "a" (swap 1 2) (sending "a" (InitRoom room) four)
      to "a" outputs `shouldBe` [ErrorResponse "The seats are fixed once the game has started."]
      seated server `shouldBe` seated four

  describe "starting" $ do
    it "hands the game its players in seat order" $
      getStateInRoom room (serverState (sending "a" (InitRoom room) (sending "a" (swap 2 3) four)))
        `shouldBe` Just (TestState ["a", "c", "b", "d"])

    it "fills the seats without a person with CPUs" $
      getStateInRoom room (serverState (sending "a" (InitRoom room) (sending "a" (swap 1 3) (roomOf ["a"]))))
        `shouldBe` Just (TestState ["cpu-1", "cpu-2", "a", "cpu-4"])

    it "is refused while a seated person is disconnected, naming them" $ do
      let (server, outputs) = request "a" (InitRoom room) (disconnect "c" four)
      to "a" outputs `shouldBe` [ErrorResponse "Cannot start while c is disconnected."]
      getStateInRoom room (serverState server) `shouldBe` Nothing
      seated server `shouldBe` seated four

    it "names everyone who is disconnected" $
      to "a" (snd (request "a" (InitRoom room) (disconnect "b" (disconnect "c" four))))
        `shouldBe` [ErrorResponse "Cannot start while b and c are disconnected."]

    it "is not held up by a watcher who is disconnected" $
      getStateInRoom room (serverState (sending "a" (InitRoom room) (disconnect "e" (enters "e" four))))
        `shouldBe` Just (TestState ["a", "b", "c", "d"])

  it "leaves a CPU's seat alone when someone joins a game under way" $ do
    let playing = sending "a" (InitRoom room) (roomOf ["a"])
    seated (enters "b" playing) `shouldBe` [person "a", CpuSeat, CpuSeat, CpuSeat]

  describe "a room with no people left" $ do
    let everyoneLeaves ids server = foldl (\next sid -> sending sid (LeaveRoom room) next) server ids
        dropped server = do
          let state = serverState server
          Map.member room (rooms state) `shouldBe` False
          Map.member room (stateByRoom state) `shouldBe` False
          Map.member room (seatsByRoom state) `shouldBe` False
          Map.member room (departures state) `shouldBe` False
          Map.member room (revisions state) `shouldBe` False

    it "is dropped after a game" $
      dropped (everyoneLeaves ["a", "b"] (sending "a" (InitRoom room) (roomOf ["a", "b"])))

    it "is dropped before one" $
      dropped (everyoneLeaves ["a", "b"] (roomOf ["a", "b"]))

    it "is kept while someone is only disconnected" $
      getRoomConnIds room (serverState (sending "a" (LeaveRoom room) (disconnect "b" (roomOf ["a", "b"]))))
        `shouldBe` ["b"]
