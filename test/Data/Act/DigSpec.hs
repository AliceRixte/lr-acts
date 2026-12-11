module Data.Act.DigSpec (spec) where

import Data.Act.Dig
import Data.Monoid (Sum (..))
import Test.Hspec
import Test.Hspec.QuickCheck

spec :: Spec
spec = do
  describe "Digging actions" $ do
    prop "acts at shallow depth from both sides" $
      \(xs :: [Int]) (s :: Int) ->
        Sum s <>$. xs == map (+ s) xs && xs .$<> Sum s == map (+ s) xs
    prop "acts on either branch from both sides" $
      \(x :: Either Int Int) (s :: Int) ->
        let expected = either (Left . (+ s)) (Right . (+ s)) x
        in Sum s <>$& x == expected && x &$<> Sum s == expected
    prop "acts on lists from both sides" $
      \(xs :: [Int]) (s :: Int) ->
        Sum s <>$& xs == map (+ s) xs && xs &$<> Sum s == map (+ s) xs
    prop "acts on pairs from both sides" $
      \(x :: Int) (y :: Int) (s :: Int) ->
        Sum s <>$& (x, y) == (x + s, y + s)
          && (x, y) &$<> Sum s == (x + s, y + s)
    prop "acts on triples from both sides" $
      \(x :: Int) (y :: Int) (z :: Int) (s :: Int) ->
        Sum s <>$& (x, y, z) == (x + s, y + s, z + s)
          && (x, y, z) &$<> Sum s == (x + s, y + s, z + s)
  describe "multiplication digging operators" $ do
    it "multiplies directly and at shallow depths" $ do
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
      ([2, 4] :: [Float]) .$* (3 :: Int) `shouldBe` [6, 12]
      ([[2], [], [4]] :: [[Float]]) ..$* (3 :: Int)
        `shouldBe` [[6], [], [12]]
    it "digs deeply through nested structures" $ do
      ([2, 4] :: [Float], (5 :: Double, 6 :: Int)) &$* (3 :: Int)
        `shouldBe` ([6, 12], (15, 18))
      ([[[2]], [], [[4]]] :: [[[Float]]]) ...$+ (3 :: Int)
        `shouldBe` [[[5]], [], [[7]]]
