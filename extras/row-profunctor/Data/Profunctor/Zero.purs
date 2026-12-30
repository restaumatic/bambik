-- | The **zero** of a profunctor: the component fed anything and
-- | emitting nothing, at every pair of types. It is `ArrowZero`'s
-- | `zeroArrow` (Haskell's `Control.Arrow`) stated over `Profunctor`,
-- | which is all it needs: what `Plus`'s `empty` is to a functor, at a
-- | profunctor's own kind.
-- |
-- | Laws: **annihilation** — `dimap f g zeroArrow = zeroArrow`. Where a
-- | profunctor has a way of putting two components side by side at one
-- | type (`Data.Profunctor.Row`'s `}[` merge), it is that operation's
-- | unit, which is how the `}[` unit is written.
-- |
-- | A profunctor with no component that emits nothing has no instance:
-- | `(->)` has none.
module Data.Profunctor.Zero
  ( class Zero
  , zeroArrow
  ) where

import Data.Profunctor (class Profunctor)

class Profunctor p <= Zero p where
  zeroArrow :: forall a b. p a b
