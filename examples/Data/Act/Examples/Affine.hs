
-- | Two-dimensional affine transformations built from a semidirect product.
--
-- Matrices are stored as rows and multiply column vectors on the left. The
-- instances assume the scalar operations obey the usual ring laws; for
-- example, floating-point arithmetic only approximates those laws.
--
-- Load this example with @cabal repl lr-acts-test@, then:
--
-- >>> :module + Examples.Affine Data.Semidirect
-- >>> let translate = LPair (V2 3 4) mempty :: Affine Integer
-- >>> let rotate = LPair mempty (M22 (V2 (V2 0 (-1)) (V2 1 0))) :: Affine Integer
-- >>> applyAffine (translate <> rotate) (V2 1 2)
-- V2 1 5
-- >>> applyAffine (rotate <> translate) (V2 1 2)
-- V2 (-6) 4
--
-- Composition is right-to-left: @translate <> rotate@ rotates first.
module Data.Act.Examples.Affine
  ( V2 (..)
  , M22 (..)
  , Affine
  , applyAffine
  ) where

import Data.Act
import Data.Semidirect

data V2 a = V2 a a
  deriving (Eq, Show)

instance Num a => Semigroup (V2 a) where
  V2 x y <> V2 x' y' = V2 (x + x') (y + y')

instance Num a => Monoid (V2 a) where
  mempty = V2 0 0

newtype M22 a = M22 (V2 (V2 a))
  deriving (Eq, Show)

instance Num a => Semigroup (M22 a) where
  M22 (V2 (V2 a b) (V2 c d)) <> M22 (V2 (V2 e f) (V2 g h)) =
    M22 (V2 (V2 (a * e + b * g) (a * f + b * h))
            (V2 (c * e + d * g) (c * f + d * h)))

instance Num a => Monoid (M22 a) where
  mempty = M22 (V2 (V2 1 0) (V2 0 1))

instance Num a => LAct (V2 a) (M22 a) where
  M22 (V2 (V2 a b) (V2 c d)) <>$ V2 x y =
    V2 (a * x + b * y) (c * x + d * y)

instance Num a => LActSg (V2 a) (M22 a)
instance Num a => LActMn (V2 a) (M22 a)
instance Num a => LActDistrib (V2 a) (M22 a)
instance Num a => LActNeutral (V2 a) (M22 a)

-- | The pair @(translation, matrix)@ represents @v -> translation + matrix*v@.
type Affine a = LSemidirect (V2 a) (M22 a)

applyAffine :: Num a => Affine a -> V2 a -> V2 a
applyAffine (LPair translation matrix) v = translation <> (matrix <>$ v)
