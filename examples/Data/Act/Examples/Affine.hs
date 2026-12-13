
-- | Two-dimensional affine transformations built from a semidirect product.
--
-- For a detailed explanation, see the tutorial in doc/tuto-affine.md
--
module Data.Act.Examples.Affine
  ( V2 (..)
  , M22 (..)
  , scaling
  , rotationZ
  , Affine2
  , affineCompositionExample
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

scaling :: Num a => a -> M22 a
scaling s = M22 (V2 (V2 s 0)
                    (V2 0 s))
rotationZ :: Floating a => a -> M22 a
rotationZ theta = M22 (V2 (V2 (cos theta) (-(sin theta)))
                          (V2 (sin theta) (cos theta)))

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
type Affine2 a = LSemidirect (V2 a) (M22 a)

instance Num a => LAct (V2 a) (Affine2 a) where
  LPair translation matrix <>$ v = translation <> (matrix <>$ v)

instance Num a => LActSg (V2 a) (Affine2 a)
instance Num a => LActMn (V2 a) (Affine2 a)

affineCompositionExample :: Floating a => Affine2 a
affineCompositionExample =  LPair (V2 1 0) (rotationZ (pi / 4))
                              <> LPair (V2 1 0) (scaling 2)
                              <> LPair (V2 1 0) (scaling (1 / 2))
