module Data.Semidirect.LazySpec (spec) where

import Data.Monoid
import qualified Data.Semidirect.Lazy as Lazy
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "LSemidirect" $ do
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
    it "Product on Sum Semigroup" $ property $
      \x s y t ->
        Lazy.RPair (Sum (x :: Int)) (Product (s :: Int))
        <> Lazy.RPair (Sum y) (Product t)
        `shouldBe`
        Lazy.RPair (Sum (x + s*y)) (Product (s*t))
    it "Product on Sum Monoid" $
      mempty `shouldBe`
        Lazy.RPair (mempty :: Sum Int) (mempty :: Product Int)
