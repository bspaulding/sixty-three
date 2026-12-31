module ReducerSafeConnsSpec (spec) where

import qualified Data.Map as Map
import GameAction
import GameState
import Player
import SixtyThree
import Test.Hspec

-- | A game that has not been dealt yet. PlayerOne bids first and PlayerFour
-- deals.
seated :: GameState
seated =
  initialGameState
    { playersByConnId =
        Map.fromList
          [ ("one", PlayerOne),
            ("two", PlayerTwo),
            ("three", PlayerThree),
            ("four", PlayerFour)
          ]
    }

spec :: Spec
spec = describe "reducerSafeConns" $ do
  let notAPlayer = Left "You are not a player in the game!"

  it "rejects every action from a connection that is not a player" $
    mapM_
      (\action -> reducerSafeConns seated "stranger" action `shouldBe` notAPlayer)
      [Deal, BidPass, Bid 25]

  it "acts as the player that the connection belongs to" $ do
    currentBid <$> reducerSafeConns seated "one" (Bid 25)
      `shouldBe` Right (Just (PlayerOne, 25))
    reducerSafeConns seated "four" Deal
      `shouldBe` reducerSafe seated (PlayerFour, Deal)

  it "does not let one connection take another player's turn" $
    reducerSafeConns seated "two" (Bid 25) `shouldBe` Left "It is not your turn!"
