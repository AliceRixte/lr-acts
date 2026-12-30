module Data.Semidirect.LazySpec (spec) where

import Data.Bifunctor (bimap)
import Data.Default (def)
import Data.Group (invert)
import Data.Monoid
import qualified Data.Semidirect.Lazy as Lazy
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

spec :: Spec
spec = do
  describe "LSemidirect" $ do
    prop "lazy left group laws" $
      \(x :: Rational) (NonZero (s :: Rational)) ->
        let a = Lazy.LPair (Sum x) (Product s)
        in a <> invert a == mempty && invert a <> a == mempty
    prop "lazy left semigroup and monoid laws" $
      \(a :: (Int, Int)) b c ->
        let pair (value, s) = Lazy.LPair (Sum value) (Product s)
            x = pair a
            y = pair b
            z = pair c
        in (x <> y) <> z == x <> (y <> z)
             && mempty <> x == x && x <> mempty == x
    prop "lazy functor and bifunctor instances" $
      \(x :: Int) (s :: Int) ->
        let l = Lazy.LPair x s
        in fmap id l == l
             && bimap (+ 1) (* 2) l == Lazy.LPair (x + 1) (s * 2)
    it "constructs the lazy default" $
      (def :: Lazy.LSemidirect Int Int) `shouldBe` Lazy.LPair 0 0
    it "Product on Sum Semigroup" $ property $
      \x s y t ->
        Lazy.LPair (Sum (x :: Int)) (Product (s :: Int))
        <> Lazy.LPair (Sum y) (Product t)
        `shouldBe`
        Lazy.LPair (Sum (x + s*y)) (Product (s*t))
    it "Product on Sum Monoid" $
      mempty `shouldBe`
        Lazy.LPair (mempty :: Sum Int) (mempty :: Product Int)
  describe "RSemidirect" $ do
    prop "lazy right group laws" $
      \(x :: Rational) (NonZero (s :: Rational)) ->
        let a = Lazy.RPair (Sum x) (Product s)
        in a <> invert a == mempty && invert a <> a == mempty
    prop "lazy right semigroup and monoid laws" $
      \(a :: (Int, Int)) b c ->
        let pair (value, s) = Lazy.RPair (Sum value) (Product s)
            x = pair a
            y = pair b
            z = pair c
        in (x <> y) <> z == x <> (y <> z)
             && mempty <> x == x && x <> mempty == x
    prop "lazy functor and bifunctor instances" $
      \(x :: Int) (s :: Int) ->
        let r = Lazy.RPair x s
        in fmap id r == r
             && bimap (+ 1) (* 2) r == Lazy.RPair (x + 1) (s * 2)
    it "constructs the lazy default" $
      (def :: Lazy.RSemidirect Int Int) `shouldBe` Lazy.RPair 0 0
    it "Product on Sum Semigroup" $ property $
      \x s y t ->
        Lazy.RPair (Sum (x :: Int)) (Product (s :: Int))
        <> Lazy.RPair (Sum y) (Product t)
        `shouldBe`
        Lazy.RPair (Sum (x*t + y)) (Product (s*t))
    it "Product on Sum Monoid" $
      mempty `shouldBe`
        Lazy.RPair (mempty :: Sum Int) (mempty :: Product Int)
