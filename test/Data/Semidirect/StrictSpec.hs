module Data.Semidirect.StrictSpec (spec) where

import Data.Bifunctor (bimap)
import Data.Default (def)
import Data.Group (invert)
import Data.Monoid
import qualified Data.Semidirect.Strict as Strict
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

spec :: Spec
spec = do
  describe "LSemidirect" $ do
    prop "strict left group laws" $
      \(x :: Rational) (NonZero (s :: Rational)) ->
        let a = Strict.LPair (Sum x) (Product s)
        in a <> invert a == mempty && invert a <> a == mempty
    prop "strict left semigroup and monoid laws" $
      \(a :: (Int, Int)) b c ->
        let pair (value, s) = Strict.LPair (Sum value) (Product s)
            x = pair a
            y = pair b
            z = pair c
        in (x <> y) <> z == x <> (y <> z)
             && mempty <> x == x && x <> mempty == x
    prop "strict functor and bifunctor instances" $
      \(x :: Int) (s :: Int) ->
        let l = Strict.LPair x s
        in fmap id l == l
             && bimap (+ 1) (* 2) l == Strict.LPair (x + 1) (s * 2)
    it "constructs the strict default" $
      (def :: Strict.LSemidirect Int Int) `shouldBe` Strict.LPair 0 0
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
    prop "strict right group laws" $
      \(x :: Rational) (NonZero (s :: Rational)) ->
        let a = Strict.RPair (Sum x) (Product s)
        in a <> invert a == mempty && invert a <> a == mempty
    prop "strict right semigroup and monoid laws" $
      \(a :: (Int, Int)) b c ->
        let pair (value, s) = Strict.RPair (Sum value) (Product s)
            x = pair a
            y = pair b
            z = pair c
        in (x <> y) <> z == x <> (y <> z)
             && mempty <> x == x && x <> mempty == x
    prop "strict functor and bifunctor instances" $
      \(x :: Int) (s :: Int) ->
        let r = Strict.RPair x s
        in fmap id r == r
             && bimap (+ 1) (* 2) r == Strict.RPair (x + 1) (s * 2)
    it "constructs the strict default" $
      (def :: Strict.RSemidirect Int Int) `shouldBe` Strict.RPair 0 0
    it "Product on Sum Semigroup" $ property $
      \x s y t ->
        Strict.RPair (Sum (x :: Int)) (Product (s :: Int))
        <> Strict.RPair (Sum y) (Product t)
        `shouldBe`
        Strict.RPair (Sum (x*t + y)) (Product (s*t))
    it "Product on Sum Monoid" $
      mempty `shouldBe`
        Strict.RPair (mempty :: Sum Int) (mempty :: Product Int)
