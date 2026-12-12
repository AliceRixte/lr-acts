{-# OPTIONS_GHC -Wno-orphans #-}

module Data.Act.InstancesSpec (spec) where

import Data.Act
import Data.Act.Laws
import Data.Complex (Complex)
import Data.Functor.Identity
import Data.Monoid
import Data.Ratio ((%))
import qualified Data.Semigroup as Sg
import GHC.Real (Ratio ((:%)))
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

instance Arbitrary a => Arbitrary (ActSelf a) where
  arbitrary = ActSelf <$> arbitrary
  shrink (ActSelf x) = ActSelf <$> shrink x

instance Arbitrary a => Arbitrary (ActSelf' a) where
  arbitrary = ActSelf' <$> arbitrary
  shrink (ActSelf' x) = ActSelf' <$> shrink x

instance Arbitrary a => Arbitrary (ActTrivial a) where
  arbitrary = ActTrivial <$> arbitrary
  shrink (ActTrivial x) = ActTrivial <$> shrink x

instance Arbitrary a => Arbitrary (ActMap a) where
  arbitrary = ActMap <$> arbitrary
  shrink (ActMap x) = ActMap <$> shrink x

instance Arbitrary a => Arbitrary (ActFold a) where
  arbitrary = ActFold <$> arbitrary
  shrink (ActFold x) = ActFold <$> shrink x

instance Arbitrary a => Arbitrary (ActFold' a) where
  arbitrary = ActFold' <$> arbitrary
  shrink (ActFold' x) = ActFold' <$> shrink x

instance Arbitrary a => Arbitrary (Sg.First a) where
  arbitrary = Sg.First <$> arbitrary
  shrink (Sg.First x) = Sg.First <$> shrink x

instance Arbitrary a => Arbitrary (Sg.Last a) where
  arbitrary = Sg.Last <$> arbitrary
  shrink (Sg.Last x) = Sg.Last <$> shrink x

spec :: Spec
spec = do
  describe "Action instances" $ do
    describe "ActSelf" $ do
      check_LActCyclic @(Sum Int) @(ActSelf (Sum Int))
      check_RActCyclic @(Sum Int) @(ActSelf (Sum Int))
      check_LActGen @(Sum Int) @(ActSelf (Sum Int))
      check_RActGen @(Sum Int) @(ActSelf (Sum Int))
      check_LTorsor @(Sum Int) @(ActSelf (Sum Int))
      check_RTorsor @(Sum Int) @(ActSelf (Sum Int))
    describe "ActSelf'" $ do
      check_LActCyclic @Int @(ActSelf' (Sum Int))
      check_RActCyclic @Int @(ActSelf' (Sum Int))
      check_LActGen @Int @(ActSelf' (Sum Int))
      check_RActGen @Int @(ActSelf' (Sum Int))
      check_LTorsor @Int @(ActSelf' (Sum Int))
      check_RTorsor @Int @(ActSelf' (Sum Int))
    describe "ActTrivial" $ do
      check_LActMnMorph @(Sum Int) @(ActTrivial (Sum Int))
      check_RActMnMorph @(Sum Int) @(ActTrivial (Sum Int))
    describe "ActMap" $ do
      check_LActMnMorph @[Int] @(ActMap (Sum Int))
      check_RActMnMorph @[Int] @(ActMap (Sum Int))
      check_LActMn @(Maybe Int) @(ActMap (Sum Int))
      check_RActMn @(Maybe Int) @(ActMap (Sum Int))
    describe "ActFold" $ do
      check_LActSg @Int @(ActFold [Sum Int])
      check_LActSg @Int @(ActFold' [Sum Int])
      prop "folds right actions from the left" $
        \xs (x :: Int) -> x $<> ActFold (map Sum xs) == foldl (+) x xs
      prop "strictly folds right actions from the left" $
        \xs (x :: Int) -> x $<> ActFold' (map Sum xs) == foldl (+) x xs
    describe "unit actor" $ do
      check_LActMnMorph_and_LTorsor @(Sum Int) @()
      check_RActMnMorph_and_RTorsor @(Sum Int) @()
      check_LActCyclic @Int @()
      check_RActCyclic @Int @()
      check_LTorsor @Int @()
      check_RTorsor @Int @()
      it "reconstructs every point from the left unit origin" $
        prop_LActCyclic @Int @() 1 `shouldBe` True
      it "reconstructs every point from the right unit origin" $
        prop_RActCyclic @Int @() 1 `shouldBe` True
      it "moves between points using the left unit torsor" $
        prop_LTorsor @Int @() 0 1 () `shouldBe` True
      it "moves between points using the right unit torsor" $
        prop_RTorsor @Int @() 0 1 () `shouldBe` True
    describe "unit actee" $ do
      check_LActMnMorph @() @(Sum Int)
      check_RActMnMorph @() @(Sum Int)
    describe "Maybe actor" $ do
      check_LActMn @Int @(Maybe (Sum Int))
      check_RActMn @Int @(Maybe (Sum Int))
    describe "pair action" $ do
      check_LActMnMorph @(Sum Int, Sum Int) @(Product Int, Product Int)
      check_RActMnMorph @(Sum Int, Sum Int) @(Product Int, Product Int)
      check_LTorsor @(Int, Int) @(Sum Int, Sum Int)
      check_RTorsor @(Int, Int) @(Sum Int, Sum Int)
    describe "Either actor" $ do
      prop "acts on the left through either branch" $
        \(x :: Int) (s :: Int) ->
          (Left (Sum s) :: Either (Sum Int) (Product Int)) <>$ x == x + s
            && (Right (Product s) :: Either (Sum Int) (Product Int)) <>$ x == x * s
      prop "acts on the right through either branch" $
        \(x :: Int) (s :: Int) ->
          x $<> (Left (Sum s) :: Either (Sum Int) (Product Int)) == x + s
            && x $<> (Right (Product s) :: Either (Sum Int) (Product Int)) == x * s
    describe "Identity actor" $ do
      check_LActMnMorph @(Sum Int) @(Identity (Product Int))
      check_RActMnMorph @(Sum Int) @(Identity (Product Int))
      check_LTorsor @Int @(Identity (Sum Int))
      check_RTorsor @Int @(Identity (Sum Int))
    describe "Identity actor and actee" $ do
      check_LActMnMorph @(Identity (Sum Int)) @(Identity (Product Int))
      check_RActMnMorph @(Identity (Sum Int)) @(Identity (Product Int))
      check_LActCyclic @(Identity Int) @(Identity (Sum Int))
      check_RActCyclic @(Identity Int) @(Identity (Sum Int))
      check_LActGen @(Identity Int) @(Identity (Sum Int))
      check_RActGen @(Identity Int) @(Identity (Sum Int))
      check_LTorsor @(Identity Int) @(Identity (Sum Int))
      check_RTorsor @(Identity Int) @(Identity (Sum Int))
    describe "Dual actor" $ do
      check_LActMnMorph @(Sum Int) @(Dual (Product Int))
      check_RActMnMorph @(Sum Int) @(Dual (Product Int))
      check_LTorsor @Int @(Dual (Sum Int))
      check_RTorsor @Int @(Dual (Sum Int))
    describe "Endo" $
      prop "acts as a left monoid action" $
        \(f :: Fun Int Int) (g :: Fun Int Int) (x :: Int) ->
          let s = Endo (applyFun f)
              t = Endo (applyFun g)
          in (s <> t) <>$ x == s <>$ (t <>$ x)
               && (mempty :: Endo Int) <>$ x == x
    describe "Boolean actions" $ do
      check_LActMn @Bool @Any
      check_RActMn @Bool @Any
      check_LActMn @Bool @All
      check_RActMn @Bool @All
    describe "First and Last" $ do
      check_LActSg @Int @(Sg.First Int)
      check_RActSg @Int @(Sg.Last Int)
      check_LActMn @Int @(First Int)
      check_RActMn @Int @(Last Int)
      check_LActCyclic @Int @(Sg.First Int)
      check_RActCyclic @Int @(Sg.Last Int)
      check_LActCyclic @Int @(First Int)
      check_RActCyclic @Int @(Last Int)
    describe "wrapped numeric cyclic actions" $ do
      check_LActCyclic @(Sum Int) @(Sum Int)
      check_RActCyclic @(Sum Int) @(Sum Int)
      check_LActGen @(Sum Int) @(Sum Int)
      check_RActGen @(Sum Int) @(Sum Int)
      check_LActCyclic @(Product Int) @(Product Int)
      check_RActCyclic @(Product Int) @(Product Int)
      check_LActGen @(Product Int) @(Product Int)
      check_RActGen @(Product Int) @(Product Int)
    describe "Sum" $ do
      check_LActMn @(Sum Int) @(Sum Int)
      check_RActMn @(Sum Int) @(Sum Int)
      check_LActCyclic @Int @(Sum Int)
      check_RActCyclic @Int @(Sum Int)
      check_LActGen @Int @(Sum Int)
      check_RActGen @Int @(Sum Int)
      check_LTorsor @Int @(Sum Int)
      check_RTorsor @Int @(Sum Int)
      it "associates left Float addition at the precision boundary" $
        prop_LActSg @Float @(Sum Float)
          (Sum 16777216) (Sum 1) (-16777216) `shouldBe` True
      it "associates right Float addition at the precision boundary" $
        prop_RActSg @Float @(Sum Float)
          (-16777216) (Sum 16777216) (Sum 1) `shouldBe` True
      approx_check_LTorsor @Float @(Sum Float)
      approx_check_RTorsor @Float @(Sum Float)
      approx_check_LTorsor @Double @(Sum Double)
      approx_check_RTorsor @Double @(Sum Double)
      approx_check_LActMn @(Complex Float) @(Sum Float)
      approx_check_RActMn @(Complex Float) @(Sum Float)
      it "distinguishes rounding error from a large associativity error" $ do
        let s = Sum (0.1 :: Double)
            t = Sum (0.2 :: Double)
            x = 0.3 :: Double
        prop_LActSg @Double @(Sum Double) s t x `shouldBe` False
        approx_prop_LActSg @Double @(Sum Double) s t x `shouldBe` True
        approx_prop_LActSg @Float @(Sum Float)
          (Sum 16777216) (Sum 1) (-16777216) `shouldBe` False
      it "compares both sides of torsor laws approximately" $ do
        let y = 0.3 :: Double
            x = 0.1 :: Double
            g = Sum (0.2 :: Double)
        prop_LTorsor @Double @(Sum Double) y x g `shouldBe` False
        prop_RTorsor @Double @(Sum Double) y x g `shouldBe` False
        approx_prop_LTorsor @Double @(Sum Double) y x g `shouldBe` True
        approx_prop_RTorsor @Double @(Sum Double) y x g `shouldBe` True
    describe "mixed Sum actions" $
      it "converts actors in both directions" $ do
        Sum (2 :: Integer) <>$ (1 :: Int) `shouldBe` 3
        (1 :: Int) $<> Sum (2 :: Integer) `shouldBe` 3
        Sum (2 :: Int) <>$ (1 :: Integer) `shouldBe` 3
        (1 :: Integer) $<> Sum (2 :: Int) `shouldBe` 3
        Sum (2 :: Integer) <>$ (1 :: Float) `shouldBe` 3
        (1 :: Float) $<> Sum (2 :: Integer) `shouldBe` 3
        Sum (2 :: Integer) <>$ (1 :: Double) `shouldBe` 3
        (1 :: Double) $<> Sum (2 :: Integer) `shouldBe` 3
        Sum (2 :: Double) <>$ (1 :: Float) `shouldBe` 3
        (1 :: Float) $<> Sum (2 :: Double) `shouldBe` 3
        Sum (2 :: Float) <>$ (1 :: Double) `shouldBe` 3
        (1 :: Double) $<> Sum (2 :: Float) `shouldBe` 3
    describe "Product" $ do
      check_LActMnMorph @(Sum Int) @(Product Int)
      check_RActMnMorph @(Sum Int) @(Product Int)
      check_LActCyclic @(Sum Int) @(Product Int)
      check_RActCyclic @(Sum Int) @(Product Int)
      check_LActGen @(Sum Int) @(Product Int)
      check_RActGen @(Sum Int) @(Product Int)
      check_LActMn @(Product Int) @(Product Int)
      check_RActMn @(Product Int) @(Product Int)
      check_LActMn @Int @(Product Int)
      check_RActMn @Int @(Product Int)
      check_LActCyclic @Int @(Product Int)
      check_RActCyclic @Int @(Product Int)
      check_LActGen @Int @(Product Int)
      check_RActGen @Int @(Product Int)
      approx_check_LActMn @(Complex Float) @(Product Float)
      approx_check_RActMn @(Complex Float) @(Product Float)
      approx_check_LActMn @(Complex Double) @(Product Double)
      approx_check_RActMn @(Complex Double) @(Product Double)
    describe "mixed Product actions" $
      it "converts actors in both directions" $ do
        Product (2 :: Integer) <>$ (3 :: Int) `shouldBe` 6
        (3 :: Int) $<> Product (2 :: Integer) `shouldBe` 6
        Product (2 :: Int) <>$ (3 :: Integer) `shouldBe` 6
        (3 :: Integer) $<> Product (2 :: Int) `shouldBe` 6
        Product (2 :: Integer) <>$ (3 :: Float) `shouldBe` 6
        (3 :: Float) $<> Product (2 :: Integer) `shouldBe` 6
        Product (2 :: Integer) <>$ (3 :: Double) `shouldBe` 6
        (3 :: Double) $<> Product (2 :: Integer) `shouldBe` 6
        Product (2 :: Double) <>$ (3 :: Float) `shouldBe` 6
        (3 :: Float) $<> Product (2 :: Double) `shouldBe` 6
        Product (2 :: Float) <>$ (3 :: Double) `shouldBe` 6
        (3 :: Double) $<> Product (2 :: Float) `shouldBe` 6
    describe "Default origins" $ do
      prop "LDefault is a left semigroup action" $
        \(s :: Int) t (x :: Int) ->
          let a = LDefault s :: LDefault 2 Int
              b = LDefault t :: LDefault 2 Int
          in (a <> b) <>$ x == a <>$ (b <>$ x)
      prop "RDefault is a right semigroup action" $
        \(s :: Int) t (x :: Int) ->
          let a = RDefault s :: RDefault 2 Int
              b = RDefault t :: RDefault 2 Int
          in x $<> (a <> b) == (x $<> a) $<> b
      check_LActCyclic @Int @(LDefault () Int)
      check_RActCyclic @Int @(RDefault () Int)
      check_LActCyclic @Bool @(LDefault 'True Bool)
      check_RActCyclic @Bool @(RDefault 'True Bool)
      check_LActCyclic @Bool @(LDefault 'False Bool)
      check_RActCyclic @Bool @(RDefault 'False Bool)
      check_LActCyclic @Int @(LDefault 2 Int)
      check_RActCyclic @Int @(RDefault 2 Int)
      check_LActCyclic @Rational @(LDefault (2 ':% 3) Rational)
      check_RActCyclic @Rational @(RDefault (2 ':% 3) Rational)
      it "uses False as the right False origin" $
        rorigin @(RDefault 'False Bool) `shouldBe` False
      it "uses the specified rational as the right origin" $
        rorigin @(RDefault (2 ':% 3) Rational) `shouldBe` (2 % 3 :: Rational)
