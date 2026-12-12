{-# LANGUAGE DerivingVia                #-}
{-# LANGUAGE AllowAmbiguousTypes        #-}

module Data.Act.ActSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Data.Monoid
import Data.Group
import Data.Act
import Data.Complex
import qualified Data.Act.Operators as Operators

newtype Days = Days Int
        deriving Show

newtype Duration = Duration Days
  deriving Show
  deriving (Semigroup, Monoid, Group) via Sum Int
  deriving (LAct Days, LActSg Days, LActMn Days, LTorsor Days)
           via (ActSelf' (Sum Int))
  deriving (RAct Days, RActSg Days, RActMn Days, RTorsor Days)
           via (ActSelf' (Sum Int))

spec :: Spec
spec = do
  describe "Action" $ do
    describe "heterogeneous operators" $
      it "adds and multiplies in both action directions" $ do
        (3 :: Int) +$ (4 :: Float) `shouldBe` 7
        (4 :: Float) $+ (3 :: Int) `shouldBe` 7
        (3 :: Int) *$ (4 :: Float) `shouldBe` 12
        (4 :: Float) $* (3 :: Int) `shouldBe` 12
    it "reexports direct and digging operators for qualified imports" $ do
      (3 :: Int) Operators.+$ (4 :: Float) `shouldBe` 7
      ([2, 4] :: [Float]) Operators.&$+ (3 :: Int) `shouldBe` [5, 7]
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
