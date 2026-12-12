# lr-acts 1.0 : left and right semigroup and monoid actions

`lr-acts` is a library that implements left and right actions (in the algebraic sense).

## What are left actions ?

A left action converts the elements of a semigroup or a monoid  `s` to some function `x -> x` on a some set `x`. In `lr-acts`, is conversion is done with the operator

``` haskell
(<>$) :: LAct x s => s -> x -> x
```

* Semigroup actions also ask that the semigroup composition agrees with function composition, i.e.

``` haskell
(s <>$) . (t <>$) === (s <> t <>$)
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

#### Some examples

Left actions are ubiquitious in mathematics. For instance, the multiplication of a matrix on a vector is a monoid action.
