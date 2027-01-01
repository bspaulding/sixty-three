{-# LANGUAGE OverloadedStrings #-}

-- | The places at a table. Nothing here is particular to one game.
module Seat where

import Data.Aeson

-- | Who is in one place. A computer player would be one more kind of occupant.
data Seat
  = FreeSeat
  | -- | Held by a connection, whether or not it has a socket just now.
    PersonSeat String
  deriving (Eq, Show)

instance ToJSON Seat where
  toJSON seat = object $ case seat of
    FreeSeat -> ["type" .= ("Free" :: String)]
    PersonSeat connId -> ["type" .= ("Person" :: String), "connId" .= connId]

freeSeats :: Int -> [Seat]
freeSeats count = replicate count FreeSeat

-- | The connections seated, in seat order.
seatedConnIds :: [Seat] -> [String]
seatedConnIds seats = [connId | PersonSeat connId <- seats]

-- | Gives the connection the first free seat, unless it has one or none is free.
takeSeat :: String -> [Seat] -> [Seat]
takeSeat connId seats
  | PersonSeat connId `elem` seats = seats
  | otherwise = case break (== FreeSeat) seats of
      (before, FreeSeat : after) -> before ++ PersonSeat connId : after
      _ -> seats

vacateSeat :: String -> [Seat] -> [Seat]
vacateSeat connId = map vacate
  where
    vacate seat = if seat == PersonSeat connId then FreeSeat else seat

-- | Exchanges who is in two places, numbered from one. There is no result if
-- either number names no seat.
swapSeats :: Int -> Int -> [Seat] -> Maybe [Seat]
swapSeats first second seats = exchange <$> at first <*> at second
  where
    numbered = zip [1 ..] seats
    at number = lookup number numbered
    exchange inFirst inSecond = map (moved inFirst inSecond) numbered
    moved inFirst inSecond (number, seat)
      | number == first = inSecond
      | number == second = inFirst
      | otherwise = seat
