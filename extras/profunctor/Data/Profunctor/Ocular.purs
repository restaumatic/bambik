-- | An **ocular**: a wrapper of a profunctor's components at every type.
-- |
-- | It is the transpose of an optic. The optic families quantify the
-- | *profunctor* (`Lens s t a b = forall p. Strong p => Optic p s t a b`)
-- | to gain access to the data; fix the profunctor and quantify the
-- | *data* instead and you gain access to the profunctor: a wrapper that
-- | keeps a component's types and, by parametricity, cannot read or
-- | produce a value flowing through it.
-- |
-- | Oculars are the endomorphisms of `p` at every type, a monoid under
-- | `identity` and `<<<`. Law, free: **naturality** — `ocular (dimap f g
-- | w) = dimap f g (ocular w)`.
-- |
-- | Where `p` has a way of putting two components side by side, a
-- | **merge** (`Data.Profunctor.Row`'s four), sliding past it is the
-- | extra law, and the admission test for anything called an ocular:
-- | one equation at each merge, for every operand `v` that is `identity`
-- | under maps:
-- |
-- | ```
-- | ocular (merge w v) = merge (ocular w) v
-- | ```
-- |
-- | An ocular owes the equation at every merge `p` has; a wrapper typed
-- | at one shape only owes the one there. A wrapper that observes what
-- | flows through — counts, buffers, replays or withholds it — breaks
-- | it, since inside the merge it sees what the merge withholds and
-- | outside what `v` emits: it is no ocular, and its signature is
-- | written out. No type tells the two apart, so the law is the test.
module Data.Profunctor.Ocular
  ( Ocular
  ) where

type Ocular :: (Type -> Type -> Type) -> Type
type Ocular p = forall a b. p a b -> p a b
