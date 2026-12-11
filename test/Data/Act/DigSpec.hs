module Data.Act.DigSpec (spec) where

import Data.Act.Dig
import Test.Hspec

spec :: Spec
spec = do
  describe "multiplication digging operators" $ do
    it "multiplies directly and at shallow depths" $ do
      (3 :: Int) *$ (4 :: Float) `shouldBe` 12
      (3 :: Int) *$. ([2, 4] :: [Float]) `shouldBe` [6, 12]
      (3 :: Int) *$.. ([[2], [], [4]] :: [[Float]])
        `shouldBe` [[6], [], [12]]
    it "digs deeply through nested structures" $
      (3 :: Int) *$& ([2, 4] :: [Float], (5 :: Double, 6 :: Int))
        `shouldBe` ([6, 12], (15, 18))
  describe "depth-three numeric digging operators" $ do
    it "adds and multiplies within three layers" $ do
      (3 :: Int) +$... ([[[2]], [], [[4]]] :: [[[Float]]])
        `shouldBe` [[[5]], [], [[7]]]
      (3 :: Int) *$... ([[[2]], [], [[4]]] :: [[[Float]]])
        `shouldBe` [[[6]], [], [[12]]]
  describe "right-action digging operators" $ do
    it "acts at shallow depths" $ do
      ([2, 4] :: [Float]) $*. (3 :: Int) `shouldBe` [6, 12]
      ([[2], [], [4]] :: [[Float]]) $*.. (3 :: Int)
        `shouldBe` [[6], [], [12]]
    it "digs deeply through nested structures" $ do
      ([2, 4] :: [Float], (5 :: Double, 6 :: Int)) $*& (3 :: Int)
        `shouldBe` ([6, 12], (15, 18))
      ([[[2]], [], [[4]]] :: [[[Float]]]) $+... (3 :: Int)
        `shouldBe` [[[5]], [], [[7]]]
