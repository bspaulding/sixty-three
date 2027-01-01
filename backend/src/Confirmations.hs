-- | Collecting everyone's agreement before the game moves on.
module Confirmations
  ( Confirmations,
    noConfirmations,
    confirm,
    unconfirmed,
  )
where

import qualified Data.Set as Set
import Player

-- | Who has agreed so far. It is never everyone, as the last to agree ends the
-- wait, and the constructor is hidden to keep it that way.
newtype Confirmations = Confirmations (Set.Set Player)
  deriving (Eq, Show)

noConfirmations :: Confirmations
noConfirmations = Confirmations Set.empty

-- | Adds a player, who may already be there. `Nothing` once all have agreed.
confirm :: Player -> Confirmations -> Maybe Confirmations
confirm player (Confirmations confirmed)
  | Set.size withPlayer == length [minBound .. maxBound :: Player] = Nothing
  | otherwise = Just (Confirmations withPlayer)
  where
    withPlayer = Set.insert player confirmed

-- | Who is still to agree, in seat order.
unconfirmed :: Confirmations -> [Player]
unconfirmed (Confirmations confirmed) =
  filter (`Set.notMember` confirmed) [minBound .. maxBound]
