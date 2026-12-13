---
lang: en
---

# lr-acts tutorial : an illustrated introduction to actions and semidirect product

__Prerequisites__ : For this tutorial, I will suppose you already know

* some linear algebra (matrices, linear transformations)
* what a semigroup and a monoid are, and how they are manipulated in Haskell (see [Data.Semigroup](https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Data-Semigroup.html) and [Data.Monoid](https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Data-Monoid.html) in `base` )

__Disclaimer__ : This tutorial was written without the help of an LLM. Please pardon my english mistakes, I'm French :-)

The aim of this tutorial is to implement the monoid of affine transformations, which allows combining translations, rotations, scaling, and, more generally, any linear transformations. The focus will be on the algebraic properties of affine transformations, and particularly, we will show that they are a particular case of a more general construction : the semi-direct product.

Before getting to affine transformations, let me introduce an algebraic notion : left monoid actions.

## Left monoid actions

A left action converts the elements of a semigroup or a monoid `s` to some function `x -> x` on a some set `x`. In `lr-acts`, is conversion is done with the operator

``` haskell
lact :: LAct x s => s -> x -> x
```

* __Semigroup action__ also ask that the semigroup composition agrees with function composition, i.e.

``` haskell
lact (s <> t) === lact s . lact t
```

* __Monoid actions__ suppose that the neutral element behaves like the identity function

``` haskell
lact mempty === id
```

In other words, `lact` is what algebraists call a morphism of monoids between `s` and `x -> x`.

#### Left actions seen as an operator

Instead of a convertion from `s` to  `x -> x`, we can think of an action as a way to make the elements of `s` act on elements of `x`. In other words, we can declare an alias for `lact` :

``` haskell
(<>$) :: LAct x s => s -> x -> x
(<>$) = lact
```

The __actor__ `s` is on the left of the operator `s <>$ x`, while the __actee__ `x` is on the right. To remember this, `<>$` is composed of the semigroup composition `<>` and the application `$`. Therefore, its signification should be understood as  "apply the actor `s` to the actee `x`".

Using the operator `<>$`, the laws for `lact` become

``` haskell
s <>$ (t <>$ x) ===  (s <> t) <>$ x
mempty <>$ x === x
```


## Left actions in practice

All right, we have an abstract notion of monoid action, but why do we care about it for programming? Well, the answer is exactly the same to the question "why do we care about semigroups?": it provides abstraction and laws for reasoning and proving nice properties on our programs.

### An intuition of affine transformations

Let's illustrate this on affine transformations. Let's first recall their mathematical definition. The following three matrices represent linear transformations that correspond respectively to the identity, a rotation of angle $\theta$, and a scaling of coefficient $\sigma$.

$$\begin{array}{c c c}
    \mathsf{I}_2 =\begin{pmatrix} 1 & 0 \\ 0 & 1\end{pmatrix}
    & \qquad
    \mathsf{R}_\theta = \begin{pmatrix}
        \cos \theta & -\sin \theta \\
        \sin \theta & \cos \theta
      \end{pmatrix}
    & \qquad
    \mathsf{S}_\sigma = \begin{pmatrix}
       \sigma & 0 \\
       0 & \sigma
      \end{pmatrix}
  \end{array}
$$

An __affine transformation__ is simply a pair composed of a translation (represented by a vector) and a linear transformation (represented by a matrix). In computer graphics, it is common to use a homogeneous matrix to represent both the translation and the translation vector. However, this results in having to store an additional row $\begin{pmatrix} 0 & 0 & 1\end{pmatrix}$ which, in our case, wastes memory for no reason. As a consequence, we will use pairs in the rest of this tutorial.


<image src="build/all-aff-en.svg" />


Intuitively, an affine transformation $\langle \vec{v}, M \rangle$ consists in moving, then applying some rotation or scaling. To combine two affine tranformations, the first linear transformation must __act__ on the second translation :
$$ \langle\vec{v} , \mathsf{A} \rangle \cdot \langle \vec{w} , \mathsf{B}\rangle = \langle \vec{v} + \mathsf{A}\vec{w} , \mathsf{AB}\rangle $$

<image src="build/aff-compose.svg" />

As a side note, this gives a nice way to position geometrical shapes in the euclidian plan. [My paper at FARM 2025](https://hal.science/hal-05357448/document) shows how to use this within a language called [Polydia](TODO), embedded Haskell. I used to generate the illustrations of this tutorial.

Our goal now will be to explore the mathematical properties of the definition above, and to implement it using the `lr-acts` library.

### Vectors

Let's first implement a 2D vector $\vec{v} = \begin{pmatrix} x \\ y \end{pmatrix}$. To do so, I got inspired by Edward Kmett's [linear](https://hackage.haskell.org/package/linear) library.

``` haskell
data V2 a = V2 a a
```

Vectors form a monoid, along with addition of vectors $\vec{v} + \vec{w}$, whose neutral element is the nul vector $\vec{0}$.

``` haskell
-- Sum of vectors
instance Num a => Semigroup (V2 a) where
  V2 x y <> V2 x' y' = V2 (x + x') (y + y')

-- Nul vector
instance Num a => Monoid (V2 a) where
  mempty = V2 0 0
```

### Linear transformations

In 2D, linear transformations allow applying rotations or scalings to the euclidian plan.

A linear transformation can be __represented__ by a $2\times 2$ matrix $A = \begin{pmatrix} a & b \\ c & d\end{pmatrix}$. Such a matrix is implemented as a 2D vector containing two 2D vectors.

``` haskell
newtype M22 a = M22 (V2 (V2 a))
```

They also form a monoid, since matrix multiplication is associative $\mathsf{A}(\mathsf{B}\mathsf{C}) = (\mathsf{A}\mathsf{B})\mathsf{C}$ and the identity matrix $\mathsf{I}_2 = \begin{pmatrix} 1 & 0 \\ 0 & 1\end{pmatrix}$ is the neutral element $\mathsf{I}_2 \mathsf{A} = \mathsf{A} = \mathsf{A} \mathsf{I}_2$

``` haskell
-- Matrix multiplication
instance Num a => Semigroup (M22 a) where
  M22 (V2 (V2 a b) (V2 c d)) <> M22 (V2 (V2 e f) (V2 g h)) =
    M22 (V2 (V2 (a * e + b * g) (a * f + b * h))
            (V2 (c * e + d * g) (c * f + d * h)))

-- Identity matrix
instance Num a => Monoid (M22 a) where
  mempty = M22 (V2 (V2 1 0) (V2 0 1))
```

### Linear transformations act on vectors

I emphasized the word __representation__, because a matrix __is not__ a linear transformation, which would be of type `V2 a -> V2 a`, i.e. a function that transforms the euclidian plan. Does this ring a bell ? Yes, we want to __convert__ matrices to linear transformations in order to apply them to a vector.

 So the question is : knowing a matrix $A$, how do we get a function on vectors ? Well, we know that multiplying $A$ by a vector $\vec{v}$ yields a second vector $A \vec{v}$. In other words, matrices __act__ on vectors, by multiplication $A \vec{v}$

``` haskell
instance Num a => LAct (V2 a) (M22 a) where
  M22 (V2 (V2 a b) (V2 c d)) <>$ V2 x y =
    V2 (a * x + b * y) (c * x + d * y)
```

This action behaves really well.  Not only is it a monoid action, but it also is distributive and neutral preserving :

1. It is a __semigroup action__, since $A(B \vec{v}) = (AB) \vec{v}$
2. It is a __monoid action__, since $I_2\vec{v} = \vec{v}$
3. It is __distributive__, since $A(\vec{v} + \vec{w}) = A\vec{v} + A\vec{w}$
4. It is __neutral preserving__, since $A\vec{0} = \vec{0}$

In `lr-acts`, these properties are enforced by typeclasses that do not contain any method.

1. `LActSg` enforces  `s <>$ (t <>$ x) ===  (s <> t) <>$ x`
2. `LActMn` enforces `mempty <>$ x === x`
3. `LActDistrib` enforces `s <>$ ( x <> y) === (s <>$ x) <> (s <>$ y)`
4. `LActNeutral` enforces `s <>$ mempty === mempty`

Let's tell Haskell those laws are verified :

``` haskell
instance Num a => LActSg (V2 a) (M22 a)
instance Num a => LActMn (V2 a) (M22 a)
instance Num a => LActDistrib (V2 a) (M22 a)
instance Num a => LActNeutral (V2 a) (M22 a)
```

When these $4$ laws are verified, `(s <>$)` is a morphism of monoids for each actor `s`. Hence we say it is an __action by morphism of monoids__. `lr-acts` declares for us a constraint synonym `LActMnMorph`.

### Affine transformations are a semi-direct product

Actions that have these property are particularly interesting, because they allow to build a __semi-direct product__, which is a generalisation of affine transformations. Basically, they are pairs such that, when combine, the acting part of the first pair is applied to the actee part of the second pair.

`lr-acts` defines it for us :

``` haskell
data LSemidirect x s = LPair
  { lactee :: x -- ^ The value being acted on
  , lactor :: s -- ^ The acting element
  }

-- For the semi-direct product to be a semigroup, the action MUST
-- satisfy LActSg x s and LActDistrib x s
instance LActSgMorph x s => Semigroup (LSemidirect x s) where
  ~(LPair x s) <> ~(LPair x' s') =
    LPair  (x <> (s <>$ x')) (s <> s')

-- For the semi-direct product to be a monoid, the action MUST
-- satisfy LActSg x s, LActMn x s, LActDistrib x s and LActNeutral x s
instance LActMnMorph x s => Monoid (LSemidirect x s) where
  mempty = LPair mempty mempty
```


In the case of affine transformation, the semidirect product is
$$ \langle\vec{v} , \mathsf{A} \rangle \cdot \langle \vec{w} , \mathsf{B}\rangle = \langle \vec{v} + \mathsf{A}\vec{w} , \mathsf{AB}\rangle $$

But this is precisely the combination of affine transformation ! So we can directly write

``` haskell
type Affine2 a = LSemidirect (V2 a) (M22 a)
```

We now have affine transformations, and we got their combination for free, thanks to semidirect products. We also are guaranted that this is indeed a monoid, thanks to the action properties.

### Applying affine transformations

Just like matrices, the pairs $\langle \vec{v}, \mathsf{A}\rangle$ are __representations__ of affine transformatsion. Actual affine transformations are of type `V2 a -> V2 a`.

We can define an action of affine pairs $\langle \vec{v}, \mathsf{A}\rangle$  on position vectors as follows
$$ \langle v, A \rangle \cdot  \vec{x} = A \vec{x} + \vec{v} $$

In other words, we are converting a pair $\langle \vec{v}, \mathsf{A}\rangle$ to an affine transformation $\vec{x} \mapsto \mathsf{A} \vec{x} + \vec{v}$.


This is a monoid action.

``` haskell
instance Num a => LAct (V2 a) (Affine a) where
  LPair translation matrix <>$ v = translation <> (matrix <>$ v)
```

1. __Semigroup action__ :
  $$\begin{array}{c l}
    \langle \vec{v}, \mathsf{A}\rangle \cdot \big(\langle \vec{w}, \mathsf{B}\rangle \cdot \vec{x}\big)
    & =  \mathsf{A}(\mathsf{B}\vec{x} + \vec{w}) +\vec{v} \\
    & =  \mathsf{A}\mathsf{B}\vec{x} + \mathsf{A}\vec{w} +\vec{v} \\
    & =  \langle \vec{v} + \mathsf{A}\vec{w} , \mathsf{AB}\rangle \cdot \vec{x} \\
    & =  \big(\langle \vec{v}, \mathsf{A}\rangle \cdot \langle \vec{w}, \mathsf{B}\rangle\big) \cdot \vec{x}
  \end{array}$$
2. __Monoid action__ : $\langle \vec{0}, \mathsf{I}_2 \rangle \cdot \vec{x} = \mathsf{I}_2\vec{x} + \vec{0} = \vec{x}$

However, this action is nor distributive, nor neutral preserving, because
1. __Distributivity fails__ :
  $$\begin{array}{r l}
    \langle \vec{v}, \mathsf{A}\rangle \cdot (\vec{x} + \vec{y})
    & = \mathsf{A}\vec{x} + \mathsf{A}\vec{y} + \vec{v} \\
    (\langle \vec{v}, \mathsf{A}\rangle \cdot \vec{x}) +
    (\langle \vec{v}, \mathsf{A}\rangle \cdot \vec{y})
    & = \mathsf{A}\vec{x} + \mathsf{A}\vec{y} + 2\vec{v}
  \end{array}$$
1. __Neutral preservation fails__ : $\langle \vec{v}, \mathsf{A}\rangle \cdot \vec{0}
    = \mathsf{A}\vec{0} + \vec{v} = \vec{v} \neq \vec{0}$

Hence, we only add two properties :

``` haskell
instance Num a => LActSg (V2 a) (Affine2 a)
instance Num a => LActMn (V2 a) (Affine2 a)
```

We now have a monoid of affine transformations, which can be applied to a vector thanks to a monoid action.

### Composition of straight lines

What's nice is that we can apply the same idea, say for 1D affine transformations (i.e. lines). Indeed, multiplication always act by morphism of monoids on addition. Using `base`'s monoids [Sum](https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Data-Monoid.html#t:Sum) and [Product](https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Data-Monoid.html#t:Product), we can directly write :

``` haskell
type Affine1 a = LSemidirect (Sum a) (Product a)
```

Its monoid instance corresponds to
$$
\langle v, a \rangle \cdot \langle w, b\rangle = \langle v + aw , ab\rangle
$$

This is precisely the coefficients of the composition of two affine lines :

$$
(x \mapsto ax + v) \circ (x \mapsto bx + w) = x \mapsto abx + v + aw
$$



Notice that this was possible only because  `lr-acts` already defines for us the following instance :

``` haskell
instance Num x => LAct (Sum x) (Product x) where
  s <>$ Sum x = Sum (s <>$ x)

instance Num x => LActSg (Sum x) (Product x)
instance Num x => LActMn (Sum x) (Product x)
instance Num x => LActDistrib (Sum x) (Product x)
instance Num x => LActNeutral (Sum x) (Product x)
```

## Conclusion

By studying action properties, we get general constructions, such as the semidirect product, which abstracts many monoid constructions, including affine transformations.

In a second tutorial, we will see that actions allow to give formal foundations to heterogeneous multiplication and addition. We will then introduce right actions, which are symetric to left actions.
