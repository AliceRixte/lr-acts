{-# LANGUAGE DerivingVia                #-}

import Test.Hspec
import Test.QuickCheck

import Data.Monoid
import Data.Group
import Data.Act
import Data.Act.Dig
import Data.Complex

import qualified Data.Semidirect.Lazy as Lazy
import qualified Data.Semidirect.Strict as Strict

newtype Days = Days Int
        deriving Show

newtype Duration = Duration Days
  deriving Show
  deriving (Semigroup, Monoid, Group) via Sum Int
  deriving (LAct Days, LActSg Days, LActMn Days, LTorsor Days)
           via (ActSelf' (Sum Int))
  deriving (RAct Days, RActSg Days, RActMn Days, RTorsor Days)
           via (ActSelf' (Sum Int))

main :: IO ()
main = hspec $ do
  describe "Semidirect" $ do
    describe "LSemidirect" $ do
      describe "Lazy" $ do
        it "Product on Sum Semigroup" $ property $
          \x s y t ->
            Lazy.LPair (Sum (x :: Int)) (Product (s :: Int))
            <> Lazy.LPair (Sum y) (Product t)
            `shouldBe`
            Lazy.LPair (Sum (x + s*y)) (Product (s*t))
        it "Product on Sum Monoid" $
          mempty `shouldBe`
            Lazy.LPair (mempty :: Sum Int) (mempty :: Product Int)
      describe "Strict" $ do
        it "Product on Sum Semigroup" $ property $
          \x s y t ->
            Strict.LPair (Sum (x :: Int)) (Product (s :: Int))
            <> Strict.LPair (Sum y) (Product t)
            `shouldBe`
            Strict.LPair (Sum (x + s*y)) (Product (s*t))
        it "Product on Sum Monoid" $
          mempty `shouldBe`
            Strict.LPair (mempty :: Sum Int) (mempty :: Product Int)
    describe "RSemidirect" $ do
      describe "Lazy" $ do
        it "Product on Sum Semigroup" $ property $
          \x s y t ->
            Lazy.RPair (Sum (x :: Int)) (Product (s :: Int))
            <> Lazy.RPair (Sum y) (Product t)
            `shouldBe`
            Lazy.RPair (Sum (x + s*y)) (Product (s*t))
        it "Product on Sum Monoid" $
          mempty `shouldBe`
            Lazy.RPair (mempty :: Sum Int) (mempty :: Product Int)
      describe "Strict" $ do
        it "Product on Sum Semigroup" $ property $
          \x s y t ->
            Strict.RPair (Sum (x :: Int)) (Product (s :: Int))
            <> Strict.RPair (Sum y) (Product t)
            `shouldBe`
            Strict.RPair (Sum (x + s*y)) (Product (s*t))
        it "Product on Sum Monoid" $
          mempty `shouldBe`
            Strict.RPair (mempty :: Sum Int) (mempty :: Product Int)

  describe "Action" $ do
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
    describe "right numeric actions" $ do
      it "supports Sum acting on itself as a monoid action" $ do
        let actMn :: RActMn x s => x -> s -> x
            actMn = ($<>)
        actMn (Sum (2 :: Int)) (Sum (3 :: Int)) `shouldBe` Sum 5
      it "converts mixed Sum actors for numeric actees" $ do
        (1 :: Int) $<> Sum (2 :: Integer) `shouldBe` 3
        (1 :: Integer) $<> Sum (2 :: Int) `shouldBe` 3
        (1 :: Float) $<> Sum (2 :: Int) `shouldBe` 3
        (1 :: Double) $<> Sum (2 :: Int) `shouldBe` 3
        ((1 :+ 2) :: Complex Float) $<> Sum (3 :: Float)
          `shouldBe` (4 :+ 2)
      it "acts on Sum with Product" $ property $
        \x s -> Sum (x :: Int) $<> Product (s :: Int)
          `shouldBe` Sum (x * s)
    describe "mixed numeric actions" $ do
      it "supports both directions for integral, Float and Double actors" $ do
        Sum (2 :: Integer) <>$ (1 :: Float) `shouldBe` 3
        (1 :: Float) $<> Sum (2 :: Integer) `shouldBe` 3
        Sum (2 :: Integer) <>$ (1 :: Double) `shouldBe` 3
        (1 :: Double) $<> Sum (2 :: Integer) `shouldBe` 3
        Sum (2 :: Float) <>$ (1 :: Float) `shouldBe` 3
        (1 :: Float) $<> Sum (2 :: Float) `shouldBe` 3
        Sum (2 :: Double) <>$ (1 :: Double) `shouldBe` 3
        (1 :: Double) $<> Sum (2 :: Double) `shouldBe` 3
        Sum (2 :: Float) <>$ (1 :: Double) `shouldBe` 3
        (1 :: Double) $<> Sum (2 :: Float) `shouldBe` 3
        Sum (2 :: Double) <>$ (1 :: Float) `shouldBe` 3
        (1 :: Float) $<> Sum (2 :: Double) `shouldBe` 3
      it "supports monoid actions on complex numbers" $ do
        let lactMn :: LActMn x s => s -> x -> x
            lactMn = (<>$)
            ractMn :: RActMn x s => x -> s -> x
            ractMn = ($<>)
            actor = Sum (3 :: Float)
            actee = (1 :+ 2) :: Complex Float
        lactMn actor actee `shouldBe` (4 :+ 2)
        ractMn actee actor `shouldBe` (4 :+ 2)
    describe "mixed Product actions" $ do
      it "supports integral actors on numeric actees in both directions" $ do
        Product (3 :: Integer) <>$ (2 :: Int) `shouldBe` 6
        (2 :: Int) $<> Product (3 :: Integer) `shouldBe` 6
        Product (3 :: Int) <>$ (2 :: Integer) `shouldBe` 6
        (2 :: Integer) $<> Product (3 :: Int) `shouldBe` 6
        Product (3 :: Integer) <>$ (2 :: Float) `shouldBe` 6
        (2 :: Float) $<> Product (3 :: Integer) `shouldBe` 6
        Product (3 :: Integer) <>$ (2 :: Double) `shouldBe` 6
        (2 :: Double) $<> Product (3 :: Integer) `shouldBe` 6
      it "supports Float and Double actors in both directions" $ do
        Product (3 :: Float) <>$ (2 :: Float) `shouldBe` 6
        (2 :: Float) $<> Product (3 :: Float) `shouldBe` 6
        Product (3 :: Double) <>$ (2 :: Double) `shouldBe` 6
        (2 :: Double) $<> Product (3 :: Double) `shouldBe` 6
        Product (3 :: Float) <>$ (2 :: Double) `shouldBe` 6
        (2 :: Double) $<> Product (3 :: Float) `shouldBe` 6
        Product (3 :: Double) <>$ (2 :: Float) `shouldBe` 6
        (2 :: Float) $<> Product (3 :: Double) `shouldBe` 6
      it "supports monoid actions on complex numbers" $ do
        let lactMn :: LActMn x s => s -> x -> x
            lactMn = (<>$)
            ractMn :: RActMn x s => x -> s -> x
            ractMn = ($<>)
            actor = Product (3 :: Float)
            actee = (1 :+ 2) :: Complex Float
        lactMn actor actee `shouldBe` (3 :+ 6)
        ractMn actee actor `shouldBe` (3 :+ 6)
    describe "ActSelf" $ do
      it "Int acts on unit" $ property $
        \x -> (x :: Int) <>$ () `shouldBe` ()
      it "Unit acts on char" $ property $
        \x -> () <>$ (x :: Char) `shouldBe` x
