module Data.Semidirect.StrictSpec (spec) where

import Data.Monoid
import qualified Data.Semidirect.Strict as Strict
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "LSemidirect" $ do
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
    it "Product on Sum Semigroup" $ property $
      \x s y t ->
        Strict.RPair (Sum (x :: Int)) (Product (s :: Int))
        <> Strict.RPair (Sum y) (Product t)
        `shouldBe`
        Strict.RPair (Sum (x + s*y)) (Product (s*t))
    it "Product on Sum Monoid" $
      mempty `shouldBe`
        Strict.RPair (mempty :: Sum Int) (mempty :: Product Int)
