{-# LANGUAGE AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Data.Act.Laws where

import Data.Act
import Data.AEq (AEq (..))
import Data.Monoid (Product (..), Sum (..))
import Data.Word (Word16)
import Data.Bits ((.|.))

import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck hiding ((===))
import Type.Reflection (Typeable, typeRep)

instance AEq a => AEq (Sum a) where
  Sum x === Sum y = x === y
  Sum x ~== Sum y = x ~== y

instance AEq a => AEq (Product a) where
  Product x === Product y = x === y
  Product x ~== Product y = x ~== y

data ActLaw =
    ActSg         -- ^ [Left]  : @ (s <> t) <>$ x == s <>$ (t <>$ x) @
                  --   [Right] : @ x $<> (s <> t) == (x $<> s) $<> t @
  | ActMn         -- ^ [Left]  : @ mempty <>$ x == x @
                  --   [Right] : @ x $<> mempty == x @
  | ActDistrib    -- ^ [Left]  : @ s <>$ (x <> y) == (s <>$ x) <> (s <>$ y) @
                  --   [Right] : @ (x <> y) $<> s == (x $<> s) <> (y $<> s) @
  | ActNeutral    -- ^ [Left]  : @ s <>$ mempty == mempty @
                  --   [Right] : @ mempty $<> s == mempty @
  | ActCyclic     -- ^ [Left]  : @ lshift x <>$ lorigin == x @
                  --   [Right] : @ rorigin $<> rshift x == x @
  -- Generator laws
  | ActGen        -- ^ [Left]  : @ snd (lshiftFromGen x) <>$ fst (lshiftFromGen x) == x @
                  --   [Right] : @ fst (rshiftFromGen x) $<> snd (rshiftFromGen x) == x @
  | FstShiftIsGen -- ^ [Left]  : @ lgenerators (fst (lshiftFromGen x)) == True @
                  --   [Right] : @ rgenerators (fst (rshiftFromGen x)) == True @
  | GenListIsGen  -- ^ [Left]  : @ lgenerators x == (x `elem` lgeneratorsList) @
                  --   [Right] : @ rgenerators x == (x `elem` rgeneratorsList) @
  -- Torsor laws
  | DiffActee     -- ^ [Left]  : @ ldiff y x <>$ x == y @
                  --   [Right] : @ x $<> rdiff y x == y @
  | DiffActor     -- ^ [Left]  : @ ldiff (g <>$ x) x == g @
                  --   [Right] : @ rdiff (x $<> g) x == g @
  deriving (Enum, Bounded)


-- | A set of action laws.
--
-- Use the monoide instance for union.
newtype ActLawSet = ActLawSet Word16

instance Semigroup ActLawSet where
  ActLawSet a <> ActLawSet b = ActLawSet (a .|. b)

instance Monoid ActLawSet where
  mempty = ActLawSet 0

fromLaw :: ActLaw -> ActLawSet
fromLaw = ActLawSet . fromIntegral . fromEnum

fromLaws :: [ActLaw] -> ActLawSet
fromLaws = foldMap fromLaw

data LawInfo = LawInfo
  { lawEquation :: String
  , lawName :: String
  }

instance Show LawInfo where
  show (LawInfo eq name) = name ++ " : " ++ eq

-- | Returns the name and equation of a left or right action law.
getLawInfo :: Either ActLaw ActLaw -> LawInfo
getLawInfo (Left ActSg) = LawInfo
  { lawEquation = "(s <> t) <>$ x == s <>$ (t <>$ x)"
  , lawName = "LActSg"
  }
getLawInfo (Right ActSg) = LawInfo
  { lawEquation = "x $<> (s <> t) == (x $<> s) $<> t"
  , lawName = "RActSg"
  }
getLawInfo (Left ActMn) = LawInfo
  { lawEquation = "mempty <>$ x == x"
  , lawName = "LActMn"
  }
getLawInfo (Right ActMn) = LawInfo
  { lawEquation = "x $<> mempty == x"
  , lawName = "RActMn"
  }
getLawInfo (Left ActDistrib) = LawInfo
  { lawEquation = "s <>$ (x <> y) == (s <>$ x) <> (s <>$ y)"
  , lawName = "LActDistrib"
  }
getLawInfo (Right ActDistrib) = LawInfo
  { lawEquation = "(x <> y) $<> s == (x $<> s) <> (y $<> s)"
  , lawName = "RActDistrib"
  }
getLawInfo (Left ActNeutral) = LawInfo
  { lawEquation = "s <>$ mempty == mempty"
  , lawName = "LActNeutral"
  }
getLawInfo (Right ActNeutral) = LawInfo
  { lawEquation = "mempty $<> s == mempty"
  , lawName = "RActNeutral"
  }
getLawInfo (Left DiffActee) = LawInfo
  { lawEquation = "ldiff y x <>$ x == y"
  , lawName = "LDiffActee"
  }
getLawInfo (Right DiffActee) = LawInfo
  { lawEquation = "x $<> rdiff y x == y"
  , lawName = "RDiffActee"
  }
getLawInfo (Left DiffActor) = LawInfo
  { lawEquation = "ldiff (g <>$ x) x == g"
  , lawName = "LDiffActor"
  }
getLawInfo (Right DiffActor) = LawInfo
  { lawEquation = "rdiff (x $<> g) x == g"
  , lawName = "RDiffActor"
  }
getLawInfo (Left ActCyclic) = LawInfo
  { lawEquation = "lshift x <>$ lorigin == x"
  , lawName = "LActCyclic"
  }
getLawInfo (Right ActCyclic) = LawInfo
  { lawEquation = "rorigin $<> rshift x == x"
  , lawName = "RActCyclic"
  }
getLawInfo (Left ActGen) = LawInfo
  { lawEquation = "snd (lshiftFromGen x) <>$ fst (lshiftFromGen x) == x"
  , lawName = "LActGen"
  }
getLawInfo (Right ActGen) = LawInfo
  { lawEquation = "fst (rshiftFromGen x) $<> snd (rshiftFromGen x) == x"
  , lawName = "RActGen"
  }
getLawInfo (Left FstShiftIsGen) = LawInfo
  { lawEquation = "lgenerators (fst (lshiftFromGen x)) == True"
  , lawName = "LFstShiftIsGen"
  }
getLawInfo (Right FstShiftIsGen) = LawInfo
  { lawEquation = "rgenerators (fst (rshiftFromGen x)) == True"
  , lawName = "RFstShiftIsGen"
  }
getLawInfo (Left GenListIsGen) = LawInfo
  { lawEquation = "lgenerators x == (x `elem` lgeneratorsList)"
  , lawName = "LGenListIsGen"
  }
getLawInfo (Right GenListIsGen) = LawInfo
  { lawEquation = "rgenerators x == (x `elem` rgeneratorsList)"
  , lawName = "RGenListIsGen"
  }

lawToPropStr :: Either ActLaw ActLaw -> String
lawToPropStr = show . getLawInfo

showActeeActor :: forall x s. (Typeable x, Typeable s) => String
showActeeActor =
  "Actee : "
  ++ show (typeRep @x)
  ++ ", Actor : "
  ++ show (typeRep @s)

prop_LActSgWith :: forall x s. LActSg x s
  => (x -> x -> Bool) -> s -> s -> x -> Bool
prop_LActSgWith eq s t x = eq (s <>$ (t <>$ x)) ((s <> t) <>$ x)

-- | Check that @s <>$ ( t <>$ x) == (s <> t) <>$ x@.
prop_LActSg :: forall x s. (LActSg x s, Eq x) => s -> s -> x -> Bool
prop_LActSg = prop_LActSgWith @x @s (==)

approx_prop_LActSg :: forall x s. (LActSg x s, AEq x) => s -> s -> x -> Bool
approx_prop_LActSg = prop_LActSgWith @x @s (~==)

-- | Check that the semigroup @s@ acts on @x@ from the left.
--
-- >>> check_LActSg @Int @(Sum Int)
--
check_LActSg :: forall x s.
  ( LActSg x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_LActSg =
  describe ("Left semigroup action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActSg)) (prop_LActSg @x @s)


prop_LActMnWith :: forall x s. LActMn x s
  => (x -> x -> Bool) -> x -> Bool
prop_LActMnWith eq x = eq ((mempty :: s) <>$ x) x

-- | Check that @mempty <>$ x == x@.
prop_LActMn :: forall x s. (LActMn x s, Eq x) => x -> Bool
prop_LActMn = prop_LActMnWith @x @s (==)

approx_prop_LActMn :: forall x s. (LActMn x s, AEq x) => x -> Bool
approx_prop_LActMn = prop_LActMnWith @x @s (~==)

-- | Check that the monoid @s@ acts on @x@ from the left.
--
-- >>> check_LActMn @Int @(Sum Int)
--
check_LActMn :: forall x s.
  ( LActMn x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_LActMn =
  describe ("Left monoid action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActSg)) (prop_LActSg @x @s)
    prop (lawToPropStr (Left ActMn)) (prop_LActMn @x @s)

-- | Check a left monoid action using 'AEq' approximate equality.
-- This uses the library's fixed tolerance and treats two NaNs as equal.
approx_check_LActMn :: forall x s.
  ( LActMn x s, Arbitrary x, Arbitrary s, Show x, Show s, AEq x
  , Typeable x, Typeable s )
  => Spec
approx_check_LActMn =
  describe ("Approximate left monoid action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActSg)) (approx_prop_LActSg @x @s)
    prop (lawToPropStr (Left ActMn)) (approx_prop_LActMn @x @s)

-- | Check that the group @s@ acts on @x@ from the left.
--
-- >>> check_LActGp @Int @(Sum Int)
--
check_LActGp :: forall x s.
  ( LActGp x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_LActGp =
  describe ("Left group action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActSg)) (prop_LActSg @x @s)
    prop (lawToPropStr (Left ActMn)) (prop_LActMn @x @s)

-- | Check that @s <>$ (x <> y) == (s <>$ x) <> (s <>$ y)@.
prop_LActDistrib :: forall x s. (LActDistrib x s, Eq x) => s -> x -> x -> Bool
prop_LActDistrib s x y = s <>$ (x <> y) == (s <>$ x) <> (s <>$ y)

-- | Check that @s@ acts distributively on @x@ from the left.
--
-- >>> check_LActDistrib @(Sum Int) @(Product Int)
--
check_LActDistrib :: forall x s.
  ( LActDistrib x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_LActDistrib =
  describe ("Left distributive action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActDistrib)) (prop_LActDistrib @x @s)

-- | Check that @s <>$ mempty == mempty@.
prop_LActNeutral :: forall x s. (LActNeutral x s, Eq x) => s -> Bool
prop_LActNeutral s = s <>$ mempty == (mempty :: x)

-- | Check that @s@ acts on @x@ from the left preserving the neutral element of
-- @x@.
--
-- >>> check_LActNeutral @(Sum Int) @(Product Int)
--
check_LActNeutral :: forall x s.
  (LActNeutral x s, Arbitrary s, Show s, Eq x, Show x, Typeable x, Typeable s)
  => Spec
check_LActNeutral =
  describe ("Left neutral-preserving action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActNeutral)) (prop_LActNeutral @x @s)

-- | Check that @s@ acts on @x@ from the left by semigroup morphisms.
--
-- >>> check_LActSgMorph @(Sum Int) @(Product Int)
--
check_LActSgMorph :: forall x s.
  ( LActSgMorph x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_LActSgMorph =
  describe ("Left action by semigroup morphisms, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActSg)) (prop_LActSg @x @s)
    prop (lawToPropStr (Left ActDistrib)) (prop_LActDistrib @x @s)

-- | Check that @s@ acts on @x@ from the left by monoid morphisms.
--
-- >>> check_LActMnMorph @(Sum Int) @(Product Int)
--
check_LActMnMorph :: forall x s.
  ( LActMnMorph x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_LActMnMorph =
  describe ("Left action by monoid morphisms, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActSg)) (prop_LActSg @x @s)
    prop (lawToPropStr (Left ActMn)) (prop_LActMn @x @s)
    prop (lawToPropStr (Left ActDistrib)) (prop_LActDistrib @x @s)
    prop (lawToPropStr (Left ActNeutral)) (prop_LActNeutral @x @s)

prop_RActSgWith :: forall x s. RActSg x s
  => (x -> x -> Bool) -> x -> s -> s -> Bool
prop_RActSgWith eq x s t = eq (x $<> (s <> t)) ((x $<> s) $<> t)

-- | Check that @x $<> (s <> t) == (x $<> s) $<> t@.
prop_RActSg :: forall x s. (RActSg x s, Eq x) => x -> s -> s -> Bool
prop_RActSg = prop_RActSgWith @x @s (==)

approx_prop_RActSg :: forall x s. (RActSg x s, AEq x) => x -> s -> s -> Bool
approx_prop_RActSg = prop_RActSgWith @x @s (~==)

-- | Check that the semigroup @s@ acts on @x@ from the right.
--
-- >>> check_RActSg @Int @(Sum Int)
--
check_RActSg :: forall x s.
  ( RActSg x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_RActSg =
  describe ("Right semigroup action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActSg)) (prop_RActSg @x @s)

prop_RActMnWith :: forall x s. RActMn x s
  => (x -> x -> Bool) -> x -> Bool
prop_RActMnWith eq x = eq (x $<> (mempty :: s)) x

-- | Check that @x $<> mempty == x@.
prop_RActMn :: forall x s. (RActMn x s, Eq x) => x -> Bool
prop_RActMn = prop_RActMnWith @x @s (==)

approx_prop_RActMn :: forall x s. (RActMn x s, AEq x) => x -> Bool
approx_prop_RActMn = prop_RActMnWith @x @s (~==)

-- | Check that the monoid @s@ acts on @x@ from the right.
--
-- >>> check_RActMn @Int @(Sum Int)
--
check_RActMn :: forall x s.
  ( RActMn x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_RActMn =
  describe ("Right monoid action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActSg)) (prop_RActSg @x @s)
    prop (lawToPropStr (Right ActMn)) (prop_RActMn @x @s)

-- | Check a right monoid action using 'AEq' approximate equality.
approx_check_RActMn :: forall x s.
  ( RActMn x s, Arbitrary x, Arbitrary s, Show x, Show s, AEq x
  , Typeable x, Typeable s )
  => Spec
approx_check_RActMn =
  describe ("Approximate right monoid action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActSg)) (approx_prop_RActSg @x @s)
    prop (lawToPropStr (Right ActMn)) (approx_prop_RActMn @x @s)

-- | Check that the group @s@ acts on @x@ from the right.
--
-- >>> check_RActGp @Int @(Sum Int)
--
check_RActGp :: forall x s.
  ( RActGp x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_RActGp =
  describe ("Right group action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActSg)) (prop_RActSg @x @s)
    prop (lawToPropStr (Right ActMn)) (prop_RActMn @x @s)

-- | Check that @(x <> y) $<> s == (x $<> s) <> (y $<> s)@.
prop_RActDistrib :: forall x s. (RActDistrib x s, Eq x) => x -> x -> s -> Bool
prop_RActDistrib x y s = (x <> y) $<> s == (x $<> s) <> (y $<> s)

-- | Check that @s@ acts distributively on @x@ from the right.
--
-- >>> check_RActDistrib @(Sum Int) @(Product Int)
--
check_RActDistrib :: forall x s.
  ( RActDistrib x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_RActDistrib =
  describe ("Right distributive action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActDistrib)) (prop_RActDistrib @x @s)

-- | Check that @mempty $<> s == mempty@.
prop_RActNeutral :: forall x s. (RActNeutral x s, Eq x) => s -> Bool
prop_RActNeutral s = mempty $<> s == (mempty :: x)

-- | Check that @s@ acts on @x@ from the right preserving the neutral element
-- of @x@.
--
-- >>> check_RActNeutral @(Sum Int) @(Product Int)
--
check_RActNeutral :: forall x s.
  (RActNeutral x s, Arbitrary s, Show s, Eq x, Show x, Typeable x, Typeable s)
  => Spec
check_RActNeutral =
  describe ("Right neutral-preserving action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActNeutral)) (prop_RActNeutral @x @s)

-- | Check that @s@ acts on @x@ from the right by semigroup morphisms.
--
-- >>> check_RActSgMorph @(Sum Int) @(Product Int)
--
check_RActSgMorph :: forall x s.
  ( RActSgMorph x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_RActSgMorph =
  describe ("Right action by semigroup morphisms, "
            ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActSg)) (prop_RActSg @x @s)
    prop (lawToPropStr (Right ActDistrib)) (prop_RActDistrib @x @s)

-- | Check that @s@ acts on @x@ from the right by monoid morphisms.
--
-- >>> check_RActMnMorph @(Sum Int) @(Product Int)
--
check_RActMnMorph :: forall x s.
  ( RActMnMorph x s, Arbitrary x, Arbitrary s, Show x, Show s, Eq x
  , Typeable x, Typeable s )
  => Spec
check_RActMnMorph =
  describe ("Right action by monoid morphisms, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActSg)) (prop_RActSg @x @s)
    prop (lawToPropStr (Right ActMn)) (prop_RActMn @x @s)
    prop (lawToPropStr (Right ActDistrib)) (prop_RActDistrib @x @s)
    prop (lawToPropStr (Right ActNeutral)) (prop_RActNeutral @x @s)

-- | Check that @lshift x <>$ lorigin == x@.
prop_LActCyclic :: forall x s. (LActCyclic x s, Eq x) => x -> Bool
prop_LActCyclic x = lshift @x @s x <>$ lorigin @s == x

-- | Check that @s@ acts cyclically on @x@ from the left.
--
-- >>> check_LActCyclic @Int @(Sum Int)
--
check_LActCyclic :: forall x s.
  (LActCyclic x s, Arbitrary x, Show x, Eq x, Typeable x, Typeable s)
  => Spec
check_LActCyclic =
  describe ("Left cyclic action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActCyclic)) (prop_LActCyclic @x @s)

-- | Check that @snd (lshiftFromGen x) <>$ fst (lshiftFromGen x) == x@.
prop_LActGen1 :: forall x s. (LActGen x s, Eq x) => x -> Bool
prop_LActGen1 x =
  let (origin, action) = lshiftFromGen @x @s x
  in action <>$ origin == x

-- | Check that @lgenerators (fst (lshiftFromGen x)) == True@.
prop_LActGen2 :: forall x s. LActGen x s => x -> Bool
prop_LActGen2 x = lgenerators @s (fst (lshiftFromGen @x @s x))

-- | Check that @lgenerators x == (x `elem` lgeneratorsList)@.
prop_LActGen3 :: forall x s. (LActGen x s, Eq x) => x -> Bool
prop_LActGen3 x = lgenerators @s x == (x `elem` lgeneratorsList @s)

-- | Check that @s@ acts on @x@ from the left using its specified generators.
--
-- The generator list must be defined, and membership tests must terminate.
--
-- >>> check_LActGen @Int @(Sum Int)
--
check_LActGen :: forall x s.
  (LActGen x s, Arbitrary x, Show x, Eq x, Typeable x, Typeable s)
  => Spec
check_LActGen =
  describe ("The action is generated by lgenerators, "
            ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Left ActGen)) (prop_LActGen1 @x @s)
    prop (lawToPropStr (Left FstShiftIsGen)) (prop_LActGen2 @x @s)
    prop (lawToPropStr (Left GenListIsGen)) (prop_LActGen3 @x @s)

-- | Check that @rorigin $<> rshift x == x@.
prop_RActCyclic :: forall x s. (RActCyclic x s, Eq x) => x -> Bool
prop_RActCyclic x = rorigin @s $<> rshift @x @s x == x

-- | Check that @s@ acts cyclically on @x@ from the right.
--
-- >>> check_RActCyclic @Int @(Sum Int)
--
check_RActCyclic :: forall x s.
  (RActCyclic x s, Arbitrary x, Show x, Eq x, Typeable x, Typeable s)
  => Spec
check_RActCyclic =
  describe ("Right cyclic action, " ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActCyclic)) (prop_RActCyclic @x @s)

-- | Check that @fst (rshiftFromGen x) $<> snd (rshiftFromGen x) == x@.
prop_RActGen1 :: forall x s. (RActGen x s, Eq x) => x -> Bool
prop_RActGen1 x =
  let (origin, action) = rshiftFromGen @x @s x
  in origin $<> action == x

-- | Check that @rgenerators (fst (rshiftFromGen x)) == True@.
prop_RActGen2 :: forall x s. RActGen x s => x -> Bool
prop_RActGen2 x = rgenerators @s (fst (rshiftFromGen @x @s x))

-- | Check that @rgenerators x == (x `elem` rgeneratorsList)@.
prop_RActGen3 :: forall x s. (RActGen x s, Eq x) => x -> Bool
prop_RActGen3 x = rgenerators @s x == (x `elem` rgeneratorsList @s)

-- | Check that @s@ acts on @x@ from the right using its specified generators.
--
-- The generator list must be defined, and membership tests must terminate.
--
-- >>> check_RActGen @Int @(Sum Int)
--
check_RActGen :: forall x s.
  (RActGen x s, Arbitrary x, Show x, Eq x, Typeable x, Typeable s)
  => Spec
check_RActGen =
  describe ("The action is generated by rgenerators, "
            ++ showActeeActor @x @s) $ do
    prop (lawToPropStr (Right ActGen)) (prop_RActGen1 @x @s)
    prop (lawToPropStr (Right FstShiftIsGen)) (prop_RActGen2 @x @s)
    prop (lawToPropStr (Right GenListIsGen)) (prop_RActGen3 @x @s)

-- | Check that @ldiff y x <>$ x == y@ and @ldiff (g <>$ x) x == g@.
prop_LTorsor :: forall x g.
  (LTorsor x g, Eq x, Eq g) => x -> x -> g -> Bool
prop_LTorsor y x g =
  prop_LDiffActee @x @g y x && prop_LDiffActor @x @g x g

-- | Check both left torsor laws using approximate equality.
approx_prop_LTorsor :: forall x g.
  (LTorsor x g, AEq x, AEq g) => x -> x -> g -> Bool
approx_prop_LTorsor y x g =
  approx_prop_LDiffActee @x @g y x && approx_prop_LDiffActor @x @g x g

-- | Check that @ldiff y x <>$ x == y@.
prop_LDiffActee :: forall x g. (LTorsor x g, Eq x) => x -> x -> Bool
prop_LDiffActee y x = ldiff @x @g y x <>$ x == y

-- | Check that @ldiff y x <>$ x ~== y@.
approx_prop_LDiffActee :: forall x g. (LTorsor x g, AEq x) => x -> x -> Bool
approx_prop_LDiffActee y x = (ldiff @x @g y x <>$ x) ~== y

-- | Check that @ldiff (g <>$ x) x == g@.
prop_LDiffActor :: forall x g. (LTorsor x g, Eq g) => x -> g -> Bool
prop_LDiffActor x g = ldiff @x @g (g <>$ x) x == g

-- | Check that @ldiff (g <>$ x) x ~== g@.
approx_prop_LDiffActor :: forall x g. (LTorsor x g, AEq g) => x -> g -> Bool
approx_prop_LDiffActor x g = ldiff @x @g (g <>$ x) x ~== g

-- | Check that the left action of @g@ makes @x@ a torsor.
--
-- >>> check_LTorsor @Int @(Sum Int)
--
check_LTorsor :: forall x g.
  ( LTorsor x g, Arbitrary x, Arbitrary g, Show x, Show g, Eq x, Eq g
  , Typeable x, Typeable g )
  => Spec
check_LTorsor =
  describe ("Left torsor, " ++ showActeeActor @x @g) $ do
    prop (lawToPropStr (Left ActSg)) (prop_LActSg @x @g)
    prop (lawToPropStr (Left ActMn)) (prop_LActMn @x @g)
    prop (lawToPropStr (Left DiffActee)) (prop_LDiffActee @x @g)
    prop (lawToPropStr (Left DiffActor)) (prop_LDiffActor @x @g)

-- | Check a left torsor using 'AEq' approximate equality.
approx_check_LTorsor :: forall x g.
  ( LTorsor x g, Arbitrary x, Arbitrary g, Show x, Show g, AEq x, AEq g
  , Typeable x, Typeable g )
  => Spec
approx_check_LTorsor =
  describe ("Approximate left torsor, " ++ showActeeActor @x @g) $ do
    prop (lawToPropStr (Left ActSg)) (approx_prop_LActSg @x @g)
    prop (lawToPropStr (Left ActMn)) (approx_prop_LActMn @x @g)
    prop (lawToPropStr (Left DiffActee)) (approx_prop_LDiffActee @x @g)
    prop (lawToPropStr (Left DiffActor)) (approx_prop_LDiffActor @x @g)

-- | Check that @g@ acts on @x@ from the left by monoid morphisms as a torsor.
--
-- >>> check_LActMnMorph_and_LTorsor @() @(ActSelf ())
--
check_LActMnMorph_and_LTorsor :: forall x g.
  ( LActMnMorph x g, LTorsor x g
  , Arbitrary x, Arbitrary g, Show x, Show g, Eq x, Eq g, Typeable x, Typeable g
  ) => Spec
check_LActMnMorph_and_LTorsor =
  describe ("Left action by monoid morphisms and left torsor, "
            ++ showActeeActor @x @g) $ do
    prop (lawToPropStr (Left ActSg)) (prop_LActSg @x @g)
    prop (lawToPropStr (Left ActMn)) (prop_LActMn @x @g)
    prop (lawToPropStr (Left ActDistrib)) (prop_LActDistrib @x @g)
    prop (lawToPropStr (Left ActNeutral)) (prop_LActNeutral @x @g)
    prop (lawToPropStr (Left DiffActee)) (prop_LDiffActee @x @g)
    prop (lawToPropStr (Left DiffActor)) (prop_LDiffActor @x @g)

-- | Check that @x $<> rdiff y x == y@ and @rdiff (x $<> g) x == g@.
prop_RTorsor :: forall x g.
  (RTorsor x g, Eq x, Eq g) => x -> x -> g -> Bool
prop_RTorsor y x g =
  prop_RDiffActee @x @g y x && prop_RDiffActor @x @g x g

-- | Check both right torsor laws using approximate equality.
approx_prop_RTorsor :: forall x g.
  (RTorsor x g, AEq x, AEq g) => x -> x -> g -> Bool
approx_prop_RTorsor y x g =
  approx_prop_RDiffActee @x @g y x && approx_prop_RDiffActor @x @g x g

-- | Check that @x $<> rdiff y x == y@.
prop_RDiffActee :: forall x g. (RTorsor x g, Eq x) => x -> x -> Bool
prop_RDiffActee y x = x $<> rdiff @x @g y x == y

-- | Check that @x $<> rdiff y x ~== y@.
approx_prop_RDiffActee :: forall x g. (RTorsor x g, AEq x) => x -> x -> Bool
approx_prop_RDiffActee y x = (x $<> rdiff @x @g y x) ~== y

-- | Check that @rdiff (x $<> g) x == g@.
prop_RDiffActor :: forall x g. (RTorsor x g, Eq g) => x -> g -> Bool
prop_RDiffActor x g = rdiff @x @g (x $<> g) x == g

-- | Check that @rdiff (x $<> g) x ~== g@.
approx_prop_RDiffActor :: forall x g. (RTorsor x g, AEq g) => x -> g -> Bool
approx_prop_RDiffActor x g = rdiff @x @g (x $<> g) x ~== g

-- | Check that the right action of @g@ makes @x@ a torsor.
--
-- >>> check_RTorsor @Int @(Sum Int)
--
check_RTorsor :: forall x g.
  ( RTorsor x g, Arbitrary x, Arbitrary g, Show x, Show g, Eq x, Eq g
  , Typeable x, Typeable g )
  => Spec
check_RTorsor =
  describe ("Right torsor, " ++ showActeeActor @x @g) $ do
    prop (lawToPropStr (Right ActSg)) (prop_RActSg @x @g)
    prop (lawToPropStr (Right ActMn)) (prop_RActMn @x @g)
    prop (lawToPropStr (Right DiffActee)) (prop_RDiffActee @x @g)
    prop (lawToPropStr (Right DiffActor)) (prop_RDiffActor @x @g)

-- | Check a right torsor using 'AEq' approximate equality.
approx_check_RTorsor :: forall x g.
  ( RTorsor x g, Arbitrary x, Arbitrary g, Show x, Show g, AEq x, AEq g
  , Typeable x, Typeable g )
  => Spec
approx_check_RTorsor =
  describe ("Approximate right torsor, " ++ showActeeActor @x @g) $ do
    prop (lawToPropStr (Right ActSg)) (approx_prop_RActSg @x @g)
    prop (lawToPropStr (Right ActMn)) (approx_prop_RActMn @x @g)
    prop (lawToPropStr (Right DiffActee)) (approx_prop_RDiffActee @x @g)
    prop (lawToPropStr (Right DiffActor)) (approx_prop_RDiffActor @x @g)

-- | Check that @g@ acts on @x@ from the right by monoid morphisms as a torsor.
--
-- >>> check_RActMnMorph_and_RTorsor @() @(ActSelf ())
--
check_RActMnMorph_and_RTorsor :: forall x g.
  ( RActMnMorph x g, RTorsor x g
  , Arbitrary x, Arbitrary g, Show x, Show g, Eq x, Eq g, Typeable x, Typeable g
  ) => Spec
check_RActMnMorph_and_RTorsor =
  describe ("Right action by monoid morphisms and right torsor, "
            ++ showActeeActor @x @g) $ do
    prop (lawToPropStr (Right ActSg)) (prop_RActSg @x @g)
    prop (lawToPropStr (Right ActMn)) (prop_RActMn @x @g)
    prop (lawToPropStr (Right ActDistrib)) (prop_RActDistrib @x @g)
    prop (lawToPropStr (Right ActNeutral)) (prop_RActNeutral @x @g)
    prop (lawToPropStr (Right DiffActee)) (prop_RDiffActee @x @g)
    prop (lawToPropStr (Right DiffActor)) (prop_RDiffActor @x @g)
