# lr-acts : left and right semigroup and monoid actions

`lr-acts` is a library that implements left and right actions (in the algebraic sense).

## What are left actions ?

A left action converts the elements of a semigroup or a monoid  `s` to some function `x -> x` on a some set `x`. In `lr-acts`, is conversion is done with the operator

``` haskell
(<>$) :: LAct x s => s -> x -> x
```

* Semigroup actions also ask that the semigroup composition agrees with function composition, i.e.

``` haskell
(s <>$) . (t <>$) === ((s <> t) <>$)
```

Equivalently, for any `x`, we must have

``` haskell
s <>$ (t <>$ x) ===  (s <> t) <>$ x
```

* Monoid actions suppose that the neutral element behaves like the identity function

``` haskell
(mempty  <>$) === id
```

Equivalently, for any `x`, we must habe

``` haskell
mempty <>$ x === x
```

## What are right actions ?

Right actions are symmetric to left actions. They also convert elements of `s`to `x -> x`, but on the right :

``` haskell
($<>) :: RAct x s => x -> s -> x
```

To convert `s` to a function, one can write  `($<> s) :: x -> x`. The main difference with left actions is that, the operation of the semigroup `s` to the __reverse__ function composition, i.e.

``` haskell
($<> t) . ($<> s) === ($<> (s <> t))
```

In other words,

``` haskell
(x $<> s) $<> t == x $<> (s <> t)
```

#### Example : affine transformations

Actions are ubiquitious in mathematics. Let's use the `lr-acts` library to implement affine transformations of the euclidean plan. Affine transformations allow to combine translations, with rotations, scalings, or any other linear transformation.


First, let us declare 2D vectors.

<code>

They form a monoid, because the addition of vectors is associative, and the nul vector is the neutral element.

<code>

Square matrices can be seen as vectors of vectors.

<code>

They also form a monoid : matrix multiplicaton is associative, and the identity matrix is the neutral element.

<code>


The multiplication of a matrix and a vector is a left action.

<code>

This action has nice properties. First of all,

1. It is a semigroup action, because $M(N\vec{v}) = M (N \vec{v})$
2. It is a monoid action, because $I_2\vec{v} = \vec{v}$

In fact this action has two additional properties :

1. It is distributive, because $M(\vec{u} + vec{v}) = M \vec{u} + m \vec{v}$
2. It preserves the neutral element, because $M\vec{0} = \vec{0}$

<code>

When these for laws are verified, both `(s <>$)` and `(<>$x)` are morphisms of monoids. Hence we say it is an __action by morphism of monoids__.

Actions that have this property are particularly interesting, because they allow to build a __semi-direct product__, which is a generalisation of affine transformations. Basically, they are pairs such that, when combine, the acting part of the first pair is applied to the actee part of the second pair.

In the case of affine transformation, the semidirect product is
$(\vec{u}, M) \cdot (\vec{v}, N) = (\vec{u} + M\vec{v}, MN)$

But this is precisely how affine transformations are defined !

<code>

We now have affine transformations, and we got their combination for free, thanks to semidirect products.
