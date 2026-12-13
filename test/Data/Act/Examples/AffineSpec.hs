{-# OPTIONS_GHC -Wno-orphans #-}

module Data.Act.Examples.AffineSpec (spec) where

import Data.Act.Examples.Affine
import Data.Semidirect
import Test.Hspec
import Test.QuickCheck
import Data.Act.Laws (check_LActMnMorph)

instance Arbitrary a => Arbitrary (V2 a) where
  arbitrary = V2 <$> arbitrary <*> arbitrary

instance Arbitrary a => Arbitrary (M22 a) where
  arbitrary = M22 <$> (V2 <$> arbitrary <*> arbitrary)

instance Arbitrary a => Arbitrary (Affine2 a) where
  arbitrary = LPair <$> arbitrary <*> arbitrary

spec :: Spec
spec = do
  describe "matrix actions" $ do
    check_LActMnMorph @(V2 Integer) @(M22 Integer)
