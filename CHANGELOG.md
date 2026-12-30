# Changelog for `lr-acts`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## 0.0 - 2025-05-22

### Added

- Left and right actions
- Semigroup, monoid and group actions
- Cyclic and generated actions
- Torsors
- Semidirect products

## 0.0.1 - 2025-05-24

- Fix deriving mechanism for Torsor instances

## 0.1 - 2025-11-29

- Rename LSemidirect and RSemidirect constructors to LPair and RPair
- Instances for ActCyclic x ()
- Add LDefault and RDefault newtypes for ActCyclic

## 0.1.1 - 2025-12-01

- Fix benchmark

## 0.2 - 2025-12-11

- Rename :
  - embedActor -> fromActor
  - embedActee -> fromActee
  - erase -> vacate
  - forget -> reset
  - unactCoerce -> unactSelf'
  - unactId -> unactTrivial

## 1.0 - unreleased

### Breaking changes

- Change the precedence of `(<>$)` and `($<>)` from 5 to 6 to match the precedence of `(<>)`
- Fix `RSemidirect` : the definition `(<>)` was wrong (not associative).
- Remove the deprecated semidirect functions `lerase`, `lforget`, `lembedActor`,
  `lembedActee`, `rerase`, `rforget`, `rembedActor`, and `rembedActee`.
- Remove unlawful instances for `Torsor x (Product x)` and `Torsor x ()`, `ActGen x ()`, and `ActCyclic x ()`, on both sides.

### Added

- Instances for `Sum` and `Product`
- Heterogeneous sum `+$`  and product `*$`
- Digging actors
- `LActGpMorph` and `RActGpMorph`, for a group that acts on a group by morphisms
- `Group` instances for `LSemidirect` and `RSemidirect`
- The semidirect products' `(<>)` and `invert` are `INLINE`, so a caller at known types specialises them
