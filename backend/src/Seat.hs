{-# LANGUAGE OverloadedStrings #-}

-- | The places at a table. Nothing here is particular to one game.
module Seat where

import Data.Aeson

-- | Who is in one place.
data Seat
  = -- | Played by the computer.
    CpuSeat
  | -- | Held by a connection, whether or not it has a socket just now.
    PersonSeat String
  deriving (Eq, Show)

instance ToJSON Seat where
  toJSON seat = object $ case seat of
    CpuSeat -> ["type" .= ("Cpu" :: String)]
    PersonSeat connId -> ["type" .= ("Person" :: String), "connId" .= connId]

cpuSeats :: Int -> [Seat]
cpuSeats count = replicate count CpuSeat

-- | The id a game knows the computer player of a seat by, numbered from one.
-- It cannot be taken for a person's, which is a UUID.
cpuConnId :: Int -> String
cpuConnId number = "cpu-" ++ show number

numbered :: [Seat] -> [(Int, Seat)]
numbered = zip [1 ..]

-- | Who plays from each seat, in seat order.
occupantConnIds :: [Seat] -> [String]
occupantConnIds = map occupant . numbered
  where
    occupant (number, CpuSeat) = cpuConnId number
    occupant (_, PersonSeat connId) = connId

-- | The computer players, in seat order.
cpuConnIds :: [Seat] -> [String]
cpuConnIds seats = [cpuConnId number | (number, CpuSeat) <- numbered seats]

-- | The people seated, in seat order.
seatedConnIds :: [Seat] -> [String]
seatedConnIds seats = [connId | PersonSeat connId <- seats]

seatNumber :: String -> [Seat] -> Maybe Int
seatNumber connId seats = lookup (PersonSeat connId) [(seat, number) | (number, seat) <- numbered seats]

-- | Gives the connection the first CPU's seat, unless it has one or there is
-- none.
takeSeat :: String -> [Seat] -> [Seat]
takeSeat connId seats
  | PersonSeat connId `elem` seats = seats
  | otherwise = case break (== CpuSeat) seats of
      (before, CpuSeat : after) -> before ++ PersonSeat connId : after
      _ -> seats

vacateSeat :: String -> [Seat] -> [Seat]
vacateSeat connId = map vacate
  where
    vacate seat = if seat == PersonSeat connId then CpuSeat else seat

-- | Exchanges who is in two places, numbered from one. There is no result if
-- either number names no seat.
swapSeats :: Int -> Int -> [Seat] -> Maybe [Seat]
swapSeats first second seats = exchange <$> at first <*> at second
  where
    at number = lookup number (numbered seats)
    exchange inFirst inSecond = map (moved inFirst inSecond) (numbered seats)
    moved inFirst inSecond (number, seat)
      | number == first = inSecond
      | number == second = inFirst
      | otherwise = seat
