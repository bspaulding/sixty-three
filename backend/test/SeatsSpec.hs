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
    it "gives a new room four, with the creator in the first" $ do
      let (server, outputs) = request "a" CreateRoom (open "a" newServerStateWS)
      seated server `shouldBe` [person "a", FreeSeat, FreeSeat, FreeSeat]
      to "a" outputs
        `shouldContain` [SeatsChanged [person "a", FreeSeat, FreeSeat, FreeSeat]]

    it "gives each joiner the first free one" $
      seated four `shouldBe` map person ["a", "b", "c", "d"]

    it "tells everyone in the room, once each" $ do
      let (_, outputs) = request "c" (JoinRoom room) (open "c" (roomOf ["a", "b"]))
          now = SeatsChanged [person "a", person "b", person "c", FreeSeat]
      map (\sid -> filter (== now) (to sid outputs)) ["a", "b", "c"]
        `shouldBe` [[now], [now], [now]]

    it "gives a fifth none" $
      seated (enters "e" four) `shouldBe` map person ["a", "b", "c", "d"]

    it "takes no second one on joining again" $
      seated (sending "b" (JoinRoom room) (roomOf ["a", "b"]))
        `shouldBe` [person "a", person "b", FreeSeat, FreeSeat]

  describe "leaving before the game" $ do
    let (left, outputs) = request "b" (LeaveRoom room) four
        now = [person "a", FreeSeat, person "c", person "d"]

    it "frees the seat and tells those still there" $ do
      seated left `shouldBe` now
      to "a" outputs `shouldContain` [SeatsChanged now]
      to "b" outputs `shouldBe` [LeftRoom]

    it "gives the free seat to the next to join" $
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

    it "moves a person to a free seat" $
      seated (sending "a" (swap 1 4) (roomOf ["a", "b"]))
        `shouldBe` [FreeSeat, person "b", FreeSeat, person "a"]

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

    it "does not count someone who is away" $ do
      let (server, outputs) = request "a" (InitRoom room) (disconnect "c" four)
      to "a" outputs `shouldBe` [ErrorResponse "Too few."]
      getStateInRoom room (serverState server) `shouldBe` Nothing

  it "forgets the seats of a room it drops" $ do
    let started = sending "a" (InitRoom room) four
        emptied = foldl (\server sid -> sending sid (LeaveRoom room) server) started ["a", "b", "c", "d"]
    Map.member room (seatsByRoom (serverState emptied)) `shouldBe` False
