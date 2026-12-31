module ShuffleSpec (spec) where

import qualified Data.List as List
import Shuffle
import System.Random
import Test.Hspec
import Test.QuickCheck

prop_same_elements :: Int -> [Int] -> Property
prop_same_elements i xs =
  List.sort xs === List.sort (fst (Shuffle.shuffle xs (mkStdGen i)))

spec :: Spec
spec = do
  describe "shuffle" $ do
    it "has the same elements, each the same number of times" $ property prop_same_elements