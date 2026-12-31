{-# LANGUAGE OverloadedStrings #-}

module UtilSpec (spec) where

import System.Random
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Util

instance Arbitrary StdGen where
  arbitrary = mkStdGen <$> arbitrary

prop_room_id_length :: StdGen -> Property
prop_room_id_length g =
  let (roomId, _) = makeRoomId g
   in length roomId === 4

spec :: Spec
spec = do
  describe "safeHead" $ do
    it "returns Just first element if non-empty" $ do
      safeHead [1] `shouldBe` Just 1
    it "returns nothing if empty" $ do
      safeHead ([] :: [Integer]) `shouldBe` Nothing

  describe "makeRoomId" $ do
    it "returns a four character string" $
      property prop_room_id_length

  describe "makeUnusedRoomId" $ do
    let g = mkStdGen 1
    let (firstId, g1) = makeRoomId g
    let (secondId, g2) = makeRoomId g1
    let (thirdId, _) = makeRoomId g2

    it "returns the first id when it is free" $ do
      fst (makeUnusedRoomId (const False) g) `shouldBe` firstId
    it "draws again while the id is taken" $ do
      fst (makeUnusedRoomId (`elem` [firstId, secondId]) g) `shouldBe` thirdId