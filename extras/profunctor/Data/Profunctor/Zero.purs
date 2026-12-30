-- | The **zero** of a profunctor: `none`, the component fed anything and
-- | emitting nothing, at every pair of types. It is `ArrowZero`'s
-- | `zeroArrow` (Haskell's `Control.Arrow`) stated over `Profunctor`,
-- | which is all it needs: what `Plus`'s `empty` is to a functor, at a
-- | profunctor's own kind.
-- |
-- | Law: **annihilation** — `dimap f g none = none`. Where a
-- | profunctor has a way of putting two components side by side, the
-- | zero is that operation's unit operand (`Data.Profunctor.Row`'s four
-- | merges).
-- |
-- | A profunctor with no component that emits nothing has no instance:
-- | `(->)` has none.
module Data.Profunctor.Zero
  ( class Zero
  , none
  ) where

import Data.Profunctor (class Profunctor)

class Profunctor p <= Zero p where
  none :: forall a b. p a b
