-----------------------------------------------------------------------------
-- |
-- Module      : Data.Semidirect.Lazy
-- Description : Lazy semidirect products
-- Copyright   : (c) Alice Rixte 2025
-- License     : BSD 3
-- Maintainer  : alice.rixte@u-bordeaux.fr
-- Stability   : unstable
-- Portability : non-portable (GHC extensions)
--
-- Semidirect products for left and right actions.
--
-- For a strict version, see "Data.Semidirect.Strict".
--
-- [Usage :]
--
-- >>> import Data.Semigroup
-- >>> LPair (Sum 1) (Product 2) <> LPair (Sum (3 :: Int)) (Product (4 :: Int))
-- LPair {lactee = Sum {getSum = 7}, lactor = Product {getProduct = 8}}
--
-- [Property checking :]
--
-- There is a @'Semigroup'@ instance for @'LSemidirect'@ (resp. @'RSemidirect'@)
-- only if there is a @'LActSgMorph'@ (resp. @'RActSgMorph'@) instance. For
-- example, @'Sum' Int@ acting on itself is not a semigroup action by morphism
-- and therefore the semidirect product is not associative :
--
-- >>> LPair (Sum 1) (Sum 2) <> LPair (Sum (3 :: Int)) (Sum (4 :: Int))
-- No instance for `LActDistrib (Sum Int) (Sum Int)'
--   arising from a use of `<>'
--
-- The same holds for the @'Monoid'@ and @'Group'@ instances of @'LSemidirect'@
-- (resp. @'RSemidirect'@), which need @'LActMnMorph'@ and @'LActGpMorph'@ (resp.
-- @'RActMnMorph'@ and @'RActGpMorph'@).
--
-----------------------------------------------------------------------------

module Data.Semidirect.Lazy
      ( LSemidirect (..)
      , lvacate
      , lreset
      , lfromActor
      , lfromActee
      , lfromPair
      , RSemidirect (..)
      , rreset
      , rvacate
      , rfromActee
      , rfromActor
      , rfromPair
       ) where

import Data.Bifunctor
import Data.Act
import Data.Group
import Data.Default

-- | A semi-direct product for a left action, where @s@ acts on @x@
--
-- @LPair x s <> LPair y t = LPair (x <> (s <>$ y)) (s <> t)@
--
data LSemidirect x s = LPair
  { lactee :: x -- ^ The value being acted on
  , lactor :: s -- ^ The acting element
  }
  deriving (Show, Read, Eq)

instance LActSgMorph x s
  => Semigroup (LSemidirect x s) where
  ~(LPair x s) <> ~(LPair x' s') =
    LPair  (x <> (s <>$ x')) (s <> s')
  {-# INLINE (<>) #-}

instance LActMnMorph x s => Monoid (LSemidirect x s) where
  mempty = LPair mempty mempty

-- | @'invert' (LPair x s) = LPair ('invert' s <>$ 'invert' x) ('invert' s)@
instance LActGpMorph x s => Group (LSemidirect x s) where
  invert ~(LPair x s) = LPair (s' <>$ invert x) s'
    where
      s' = invert s
  {-# INLINE invert #-}

instance (Default x, Default s) => Default (LSemidirect x s) where
  def = LPair def def

instance Functor (LSemidirect x) where
  fmap f a = a {lactor = f (lactor a)}

instance Bifunctor LSemidirect where
  first f a = a {lactee = f (lactee a)}
  second = fmap


-- | Replace the actee with @mempty@.
lvacate :: Monoid x => LSemidirect x s -> LSemidirect x s
lvacate a = a {lactee = mempty}

-- | Replace the actor with @mempty@.
lreset :: Monoid s => LSemidirect x s -> LSemidirect x s
lreset a = a {lactor = mempty}

-- |  Make a semidirect pair whose actee is @mempty@.
lfromActor :: Monoid x => s -> LSemidirect x s
lfromActor s = LPair mempty s

-- |  Make a semidirect pair whose actor is @mempty@.
lfromActee :: Monoid s => x -> LSemidirect x s
lfromActee x = LPair x mempty

-- | Converts a pair into a semidirect product element.
lfromPair :: (x,s) -> LSemidirect x s
lfromPair (x,s) = LPair x s


------------------------------------------------------------------------------

-- |  A semidirect product for a right action, where @s@ acts on @x@
--
-- @RPair x s <> RPair y t = RPair ((x $<> t) <> y) (s <> t)@
--
data RSemidirect x s = RPair
  { ractee :: x -- ^ The value being acted on
  , ractor :: s -- ^ The acting element
  }
  deriving (Show, Read, Eq)

instance (Default x, Default s) => Default (RSemidirect x s) where
  def = RPair def def

instance RActSgMorph x s
  => Semigroup (RSemidirect x s) where
  ~(RPair x s) <> ~(RPair x' s') =
    RPair  ((x $<> s') <> x') (s <> s')
  {-# INLINE (<>) #-}

instance RActMnMorph x s => Monoid (RSemidirect x s) where
  mempty = RPair mempty mempty

-- | @'invert' (RPair x s) = RPair ('invert' x $<> 'invert' s) ('invert' s)@
instance RActGpMorph x s => Group (RSemidirect x s) where
  invert ~(RPair x s) = RPair (invert x $<> s') s'
    where
      s' = invert s
  {-# INLINE invert #-}

instance Functor (RSemidirect x) where
  fmap f a = a {ractor = f (ractor a)}

instance Bifunctor RSemidirect where
  first f a = a {ractee = f (ractee a)}
  second = fmap

-- | Replace the actee with @mempty@.
rvacate :: Monoid x => RSemidirect x s -> RSemidirect x s
rvacate a = a {ractee = mempty}

-- | Replace the actor with @mempty@.
rreset :: Monoid s => RSemidirect x s -> RSemidirect x s
rreset a = a {ractor = mempty}

-- |  Make a semidirect pair whose actee is @mempty@.
rfromActor :: Monoid x => s -> RSemidirect x s
rfromActor s = RPair mempty s

-- |  Make a semidirect pair whose actor is @mempty@.
rfromActee :: Monoid s => x -> RSemidirect x s
rfromActee x = RPair x mempty

-- | Convert a pair into a semidirect product element
rfromPair :: (x,s) -> RSemidirect x s
rfromPair (x,s) = RPair x s
