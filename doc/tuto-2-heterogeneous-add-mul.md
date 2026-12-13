## Right actions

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
