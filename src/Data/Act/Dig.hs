{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TypeFamilyDependencies #-}

--------------------------------------------------------------------------------
-- |
--
-- Module      :  Data.Act.Dig
-- Description :  Digging actors.
-- Copyright   :  (c) Alice Rixte 2024
-- License     :  BSD 3
-- Maintainer  :  alice.rixte@u-bordeaux.fr
-- Stability   :  unstable
-- Portability :  non-portable (GHC extensions)
--
-- A digging actor tries to act on every element of a structure.
--
-- Digging actors are very experimental. Use them at your own risk. Any
-- feedback would be very welcome.
--
-- = Usage
--
-- == Deep digging
--
-- Deep digging, for example with '(+$&)', tries to act as deep as possible:
--
-- >>> (3 :: Int) +$& (3 :: Float,(4 :: Double, 3 :: Int,(4 :: Integer ,5,6)),5)
-- (6.0,(7.0,6,(7,8,9)),8)
--
-- Since they try to dig indefinitely, deep digging operators end with the
-- character @&@, which represents infinity.
--
-- == Shallow digging
--
-- Sometimes, we do not want to dig too deep. For example, here the digger goes
-- inside the string, which is not what we want.
--
-- >>> ActSelf "Awesome " <>$& [["turtle"], ["fish"]]
-- <interactive>:20:20: error: [GHC-39999]
--     * No instance for `LAct Char (ActSelf String)'
--
-- Shallow digging solves this problem: it has a maximum digging depth. Here,
-- we only dig twice with '(<>$..)', so we do not enter the string:
--
-- >>> ActSelf "Awesome " <>$.. [["turtle"], ["fish"]]
-- [["Awesome turtle"],["Awesome fish"]]
--
-- The number of dots is the depth of the digging.
--
-- = #digging-instances# Digging instances
--
-- To make a data type diggable, you need to provide a diggable 'LAct' (resp.
-- 'RAct') instance. This library provides a mechanism to get both shallow and
-- deep digging by providing a single instance that specifies one digging step.
--
-- Use t'ActDig' to declare a digging step, and t'ActDigMore' to call the next
-- digging steps. For example, here is the instance for digging inside lists:
--
-- @
-- instance LAct x (ActDigMore d s)
--    => LAct [x] (ActDig d s) where
--    ActDig s <>$ x = map (ActDigMore \@d s <>$) x
--    {-# INLINE (<>$) #-}
-- @
--
--------------------------------------------------------------------------------

module Data.Act.Dig
  (
  -- * Operators
    (<>$&)
    , ($<>&)
  , (<>$.)
    , ($<>.)
  , (<>$..)
    , ($<>..)
  , (<>$...)
    , ($<>...)
  , (+$)
    , ($+)
  , (+$&)
    , ($+&)
  , (+$.)
    , ($+.)
  , (+$..)
    , ($+..)
  , (+$...)
    , ($+...)
  , (*$)
    , ($*)
  , (*$&)
    , ($*&)
  , (*$.)
    , ($*.)
  , (*$..)
    , ($*..)
  , (*$...)
    , ($*...)
  -- * Diggers
  , ActShallow
  , pattern ActShallow
  , ActDeep
  , pattern ActDeep
  -- * Helpers for digging instances
  , ActDig
  , pattern ActDig
  , ActDigMore
  , pattern ActDigMore

) where

import Data.Monoid
import Data.Group

import Data.Act.Act

----------------------------------- Diggers ------------------------------------


-- | Two digging modes: once for shallow acting, indefinitely for deep acting.
data Dig = Once | Indefinitely

-- | Should we dig more?
type family DigMore d = r | r -> d  where
  DigMore Once = Nothing                    -- No, we just dug
  DigMore Indefinitely = Just Indefinitely  -- Yes, we need to reach the bottom

-- | This action should not be used directly.
--
-- The point is that we want to declare only one digging instance, and get
-- t'ActShallow' and t'ActDeep' for free.
--
newtype ActDig' (d :: Maybe Dig) s = ActDig' {unactDig :: s}
  deriving stock (Show, Eq)
  deriving newtype (Semigroup, Monoid, Group)

-- | t'ActDig' is only useful for declaring instances; see
-- <#digging-instances digging instances>.
type ActDig d s = ActDig' (Just d) s

-- | t'ActDigMore' is only useful for declaring instances; see
-- <#digging-instances digging instances>.
type ActDigMore d s = ActDig' (DigMore d) s

-- | Acts on every element of a structure.
--
-- Typically:
--
-- * it acts on sum types by acting on their contents
-- * it acts on product types by acting on each component and then combining the
--   results using the 'Semigroup' operation of @s@
--
-- Unlike t'ActDeep', this action only tries to deconstruct @x@ once.
--
-- For example, with v'ActShallow' and '(<>$)':
--
-- >>> ActShallow (Sum (1 :: Int)) <>$ ([1, 2, 3] :: [Int])
-- [2,3,4]
--
-- >>> ActShallow (Sum (1 :: Int)) <>$ (1 :: Int, 2.5 :: Float, pi :: Double)
-- (2,3.5,4.141592653589793)
--
type ActShallow s = ActDig Once s

-- | Acts on every element of a structure.
--
-- Typically:
--
-- * it acts on sum types by acting on their contents
-- * it acts on product types by acting on each component and then combining the
--   results using the 'Semigroup' operation of @s@
--
-- Unlike t'ActShallow', this action tries to deconstruct @x@ as much as it
-- can, and only stops when it reaches the bottom.
--
-- For example, with v'ActDeep' and '(<>$)':
--
-- >>> ActDeep (Sum (3 :: Int)) <>$ (3,(4,5),(2,[3,2,1]))
-- (6,(7,8),(5,[6,5,4]))
--
type ActDeep s = ActDig Indefinitely s


-- | Pretend t'ActDig' is a newtype.
pattern ActDig :: forall d s. s -> ActDig d s
pattern ActDig s = ActDig' s

{-# COMPLETE ActDig #-}

-- | Pretend t'ActShallow' is a newtype.
pattern ActShallow :: s -> ActShallow s
pattern ActShallow s = ActDig' @(Just Once) s

{-# COMPLETE ActShallow #-}

-- | Pretend t'ActDigMore' is a newtype.
pattern ActDigMore :: forall d s. s -> ActDigMore d s
pattern ActDigMore s = ActDig' s

{-# COMPLETE ActDigMore #-}

-- | Pretend t'ActDeep' is a newtype.
pattern ActDeep :: s -> ActDeep s
pattern ActDeep s = ActDig @Indefinitely s

{-# COMPLETE ActDeep #-}

---------------------------------- Operators -----------------------------------

-- | Deep left action: '(<>$&)'.
--
-- >>> Sum (3 :: Int) <>$& ([2,4] :: [Float], (5 :: Double, 6 :: Int))
-- ([5.0,7.0],(8.0,9))
--
(<>$&) :: LAct x (ActDeep s) => s -> x -> x
(<>$&) s = (ActDeep s <>$)

-- | Deep right action: '($<>&)'.
($<>&) :: RAct x (ActDeep s) => x -> s -> x
x $<>& s = x $<> ActDeep s

-- | Shallow left action of depth 1: '(<>$.)'.
--
-- >>> ActSelf "Awesome " <>$. ["turtle", "fish"]
-- ["Awesome turtle","Awesome fish"]
--
(<>$.) :: LAct x (ActShallow s) => s -> x -> x
(<>$.) s = (ActShallow s <>$)

-- | Shallow right action of depth 1: '($<>.)'.
($<>.) :: RAct x (ActShallow s) => x -> s -> x
x $<>. s = x $<> ActShallow s

-- | Shallow left action of depth 2: '(<>$..)'.
--
-- >>> ActSelf "Awesome " <>$.. ([["turtle"], ["fish"]])
-- [["Awesome turtle"],["Awesome fish"]]
--
(<>$..) :: LAct x (ActShallow (ActShallow s)) => s -> x -> x
(<>$..) s = (ActShallow (ActShallow s) <>$)

-- | Shallow right action of depth 2: '($<>..)'.
($<>..) :: RAct x (ActShallow (ActShallow s)) => x -> s -> x
x $<>.. s = x $<> ActShallow (ActShallow s)

-- | Shallow left action of depth 3: '(<>$...)'.
--
-- >>> ActSelf "Awesome " <>$... ([["turtle"], ["fish"]], [["whale"]])
-- ([["Awesome turtle"],["Awesome fish"]],[["Awesome whale"]])
--
(<>$...) :: LAct x (ActShallow (ActShallow (ActShallow s))) => s -> x -> x
(<>$...) s = (ActShallow (ActShallow (ActShallow s)) <>$)

-- | Shallow right action of depth 3: '($<>...)'.
($<>...) :: RAct x (ActShallow (ActShallow (ActShallow s))) => x -> s -> x
x $<>... s = x $<> ActShallow (ActShallow (ActShallow s))


-- | Heterogeneous addition: '(+$)'.
--
-- >>> (3 :: Int) +$ (4 :: Float)
-- 7.0
--
-- There is no digging:
--
-- >>>  (3 :: Int) +$ ([2,4] :: [Float])
-- <interactive>:8:12: error: [GHC-39999]
--     * No instance for `LAct [Float] (Sum Int)'
--         arising from a use of `+$'
--
(+$) :: LAct x (Sum s) => s -> x -> x
s +$ x = Sum s <>$ x

-- | Heterogeneous right addition: '($+)'.
($+) :: RAct x (Sum s) => x -> s -> x
x $+ s = x $<> Sum s

-- | Heterogeneous addition with deep digging: '(+$&)'.
--
-- >>> (3 :: Int) +$& (3,(4,3,(4,5,6)),5)
-- (6,(7,6,(7,8,9)),8)
--
(+$&) :: LAct x (ActDeep (Sum s)) => s -> x -> x
(+$&) s = (ActDeep (Sum s) <>$)

-- | Heterogeneous right addition with deep digging: '($+&)'.
($+&) :: RAct x (ActDeep (Sum s)) => x -> s -> x
x $+& s = x $<> ActDeep (Sum s)

-- | Heterogeneous addition of depth 1: '(+$.)'.
--
-- For comparison, '(+$)' does not dig:
--
-- >>> (3 :: Int) +$ (4 :: Float)
-- 7.0
--
-- With '(+$.)':
--
-- >>> (3 :: Int) +$. ([2,4] :: [Float])
-- [5.0,7.0]
--
-- >>>  (3 :: Int) +$. ([[2],[4]] :: [[Float]])
-- <interactive>:11:12: error: [GHC-39999]
--     * No instance for `LAct [Float] (Sum Int)'
--         arising from a use of `+$.'
--
(+$.) :: LAct x (ActShallow (Sum s)) => s -> x -> x
(+$.) s = (ActShallow (Sum s) <>$)

-- | Heterogeneous right addition of depth 1: '($+.)'.
($+.) :: RAct x (ActShallow (Sum s)) => x -> s -> x
x $+. s = x $<> ActShallow (Sum s)

-- | Heterogeneous addition of depth 2: '(+$..)'.
--
-- >>> (3 :: Int) +$.. ([[2],[4]] :: [[Float]])
-- [[5.0],[7.0]]
--
(+$..) :: LAct x (ActShallow (ActShallow (Sum s))) => s -> x -> x
(+$..) s = (ActShallow (ActShallow (Sum s)) <>$)

-- | Heterogeneous right addition of depth 2: '($+..)'.
($+..) :: RAct x (ActShallow (ActShallow (Sum s))) => x -> s -> x
x $+.. s = x $<> ActShallow (ActShallow (Sum s))

-- | Heterogeneous addition of depth 3: '(+$...)'.
--
-- >>> (3 :: Int) +$... ([[[2]], [[4]]] :: [[[Float]]])
-- [[[5.0]],[[7.0]]]
--
(+$...) :: LAct x (ActShallow (ActShallow (ActShallow (Sum s)))) => s -> x -> x
(+$...) s = (ActShallow (ActShallow (ActShallow (Sum s))) <>$)

-- | Heterogeneous right addition of depth 3: '($+...)'.
($+...) :: RAct x (ActShallow (ActShallow (ActShallow (Sum s)))) => x -> s -> x
x $+... s = x $<> ActShallow (ActShallow (ActShallow (Sum s)))

-- | Heterogeneous multiplication without digging: '(*$)'.
--
-- >>> (3 :: Int) *$ (4 :: Float)
-- 12.0
--
(*$) :: LAct x (Product s) => s -> x -> x
s *$ x = Product s <>$ x

-- | Heterogeneous right multiplication: '($*)'.
($*) :: RAct x (Product s) => x -> s -> x
x $* s = x $<> Product s

-- | Heterogeneous multiplication with deep digging: '(*$&)'.
--
-- >>> (3 :: Int) *$& ([2,4] :: [Float], (5 :: Double, 6 :: Int))
-- ([6.0,12.0],(15.0,18))
--
(*$&) :: LAct x (ActDeep (Product s)) => s -> x -> x
(*$&) s = (ActDeep (Product s) <>$)

-- | Heterogeneous right multiplication with deep digging: '($*&)'.
($*&) :: RAct x (ActDeep (Product s)) => x -> s -> x
x $*& s = x $<> ActDeep (Product s)

-- | Heterogeneous multiplication of depth 1: '(*$.)'.
--
-- >>> (3 :: Int) *$. ([2,4] :: [Float])
-- [6.0,12.0]
--
(*$.) :: LAct x (ActShallow (Product s)) => s -> x -> x
(*$.) s = (ActShallow (Product s) <>$)

-- | Heterogeneous right multiplication of depth 1: '($*.)'.
($*.) :: RAct x (ActShallow (Product s)) => x -> s -> x
x $*. s = x $<> ActShallow (Product s)

-- | Heterogeneous multiplication of depth 2: '(*$..)'.
--
-- >>> (3 :: Int) *$.. ([[2],[4]] :: [[Float]])
-- [[6.0],[12.0]]
--
(*$..) :: LAct x (ActShallow (ActShallow (Product s))) => s -> x -> x
(*$..) s = (ActShallow (ActShallow (Product s)) <>$)

-- | Heterogeneous right multiplication of depth 2: '($*..)'.
($*..) :: RAct x (ActShallow (ActShallow (Product s))) => x -> s -> x
x $*.. s = x $<> ActShallow (ActShallow (Product s))

-- | Heterogeneous multiplication of depth 3: '(*$...)'.
--
-- >>> (3 :: Int) *$... ([[[2]], [[4]]] :: [[[Float]]])
-- [[[6.0]],[[12.0]]]
--
(*$...) :: LAct x (ActShallow (ActShallow (ActShallow (Product s)))) => s -> x -> x
(*$...) s = (ActShallow (ActShallow (ActShallow (Product s))) <>$)

-- | Heterogeneous right multiplication of depth 3: '($*...)'.
($*...) :: RAct x (ActShallow (ActShallow (ActShallow (Product s)))) => x -> s -> x
x $*... s = x $<> ActShallow (ActShallow (ActShallow (Product s)))

------------------------------ Digging instances -------------------------------


instance LAct x s => LAct x (ActDig' 'Nothing s) where
  ActDig' s <>$ x = s <>$ x
  {-# INLINE (<>$) #-}

instance RAct x s => RAct x (ActDig' 'Nothing s) where
  x $<> ActDig' s = x $<> s
  {-# INLINE ($<>) #-}

instance {-# INCOHERENT #-}
  LAct x s => LAct x (ActDig d s) where
  ActDig s <>$ x = s <>$ x
  {-# INLINE (<>$) #-}

instance {-# INCOHERENT #-}
  RAct x s => RAct x (ActDig d s) where
  x $<> ActDig s = x $<> s
  {-# INLINE ($<>) #-}

instance
  ( LAct x0 (ActDigMore d s)
  , LAct x1 (ActDigMore d s)
  )
  => LAct (Either x0 x1) (ActDig d s) where
  ActDig s <>$ Left  x0 = Left  $ ActDigMore @d s <>$ x0
  ActDig s <>$ Right x1 = Right $ ActDigMore @d s <>$ x1
  {-# INLINE (<>$) #-}

instance
  ( RAct x0 (ActDigMore d s)
  , RAct x1 (ActDigMore d s)
  )
  => RAct (Either x0 x1) (ActDig d s) where
  Left  x0 $<> ActDig s = Left  $ x0 $<> ActDigMore @d s
  Right x1 $<> ActDig s = Right $ x1 $<> ActDigMore @d s
  {-# INLINE ($<>) #-}

instance
  ( LAct x (ActDigMore d s))
  => LAct [x] (ActDig d s) where
  ActDig s <>$ x = map (ActDigMore @d s <>$) x
  {-# INLINE (<>$) #-}

instance
  ( RAct x (ActDigMore d s))
  => RAct [x] (ActDig d s) where
  x $<> ActDig s = map ($<> ActDigMore @d s) x
  {-# INLINE ($<>) #-}

instance
  ( LAct x0 (ActDigMore d s)
  , LAct x1 (ActDigMore d s)
  )
  => LAct (x0, x1) (ActDig d s) where
  ActDig s <>$ (x0, x1) = (ActDigMore @d s <>$ x0, ActDigMore @d s <>$ x1)
  {-# INLINE (<>$) #-}

instance
  ( RAct x0 (ActDigMore d s)
  , RAct x1 (ActDigMore d s)
  )
  => RAct (x0, x1) (ActDig d s) where
  (x0, x1) $<> ActDig s =
    (x0 $<> ActDigMore @d s, x1 $<> ActDigMore @d s)
  {-# INLINE ($<>) #-}

instance
  ( LAct x0 (ActDigMore d s)
  , LAct x1 (ActDigMore d s)
  , LAct x2 (ActDigMore d s)
  )
  => LAct (x0, x1, x2) (ActDig d s) where
  ActDig s <>$ (x0, x1, x2) = (ActDigMore @d s <>$ x0, ActDigMore @d s <>$ x1, ActDigMore @d s <>$ x2)
  {-# INLINE (<>$) #-}

instance
  ( RAct x0 (ActDigMore d s)
  , RAct x1 (ActDigMore d s)
  , RAct x2 (ActDigMore d s)
  )
  => RAct (x0, x1, x2) (ActDig d s) where
  (x0, x1, x2) $<> ActDig s =
    (x0 $<> ActDigMore @d s, x1 $<> ActDigMore @d s, x2 $<> ActDigMore @d s)
  {-# INLINE ($<>) #-}
