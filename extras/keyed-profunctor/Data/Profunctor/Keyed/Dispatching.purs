-- | The **keyed dispatch**: the `+→+` member of the keyed square, `Choice`'s
-- | analogue over a runtime key — entities fed one at a time, each reaching
-- | exactly the instance its key names, that instance's emissions leaving
-- | as they come. Where `Choice` dispatches one *static* case to its one
-- | handler, this dispatches one *runtime* case: an unknown key
-- | instantiates a new instance (a new case, not an error), a known key
-- | re-feeds its instance.
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the entity's row, the entity typed at its whole row on both
-- | sides, the key re-set on every emission from the fed row.
-- |
-- | ## Laws
-- |
-- |   * **wire** — `dispatching identity ≈ identity`.
-- |   * **naturality** — `dispatching (dimap f g p) ≈ dimap (map f) (map g)
-- |     (dispatching p)`.
-- |   * **singleton** — fed one key only, `dispatching p ≈ second p`.
-- |   * **one instance per key** — a known key reaches the registration its
-- |     first appearance made; an unknown key makes a new one.
-- |   * **no forgetting** — absence of a key is no signal, so no instance
-- |     is ever removed.
-- |
-- | ## Forms
-- |
-- | `dispatched @l`, `dispatchedOf @l proj` and `dispatchedOn @l @c`, each
-- | described at its definition.
-- |
-- | ## The carrier
-- |
-- | The instance is the carrier's: `PUI` holds a generic `Hosting m node
-- | =>` instance, one registration per key value, never detached or
-- | restacked.
module Data.Profunctor.Keyed.Dispatching
  ( class Dispatching
  , dispatching
  , dispatched
  , dispatchedOf
  , dispatchedOn
  ) where

import Prelude

import Data.Profunctor (class Profunctor, dimap, lcmap)
import Data.Profunctor.Keyed (keyRestored, keyed)
import Data.Profunctor.Row (class VariantToVariant, focusCase)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple)
import Prim.Row (class Cons)

-- | The class primitive: one instance per key value, the entity riding
-- | beside its key and each emission leaving beside the key it was fed
-- | under. Carriers implement this; the vocabulary form is `dispatched @l`.
class Profunctor p <= Dispatching p where
  dispatching :: forall k a b. Ord k => p a b -> p (Tuple k a) (Tuple k b)

-- | One instance per value of the entity's identity field `l`, the entity
-- | typed at its whole row on both sides and the key re-set from the input
-- | on every emission.
dispatched :: forall @l r r1 p k b1 b2. Dispatching p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => p { | r } { | r1 } -> p { | r } { | r1 }
dispatched w = withStructuralOrd @k (dimap (keyed @l) (keyRestored @l) (dispatching w))

-- | `dispatched` over a projection of the fed value to one entity
-- | (`( listItem $ text flightLine ) # dispatchedOf @"code" arrival`,
-- | departures).
dispatchedOf :: forall @l r r1 p k b1 b2 a. Dispatching p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => (a -> { | r }) -> p { | r } { | r1 } -> p a { | r1 }
dispatchedOf f w = lcmap f (dispatched @l w)

-- | `dispatched` for an entity arriving as case `c` of an event row, every
-- | other case passing: the case prism `focusCase @c`, the `+→+` merge
-- | beside the wire, over the bare form.
dispatchedOn :: forall @l @c r r1 p k b1 b2 b3 v1 v2. Dispatching p => VariantToVariant p => IsSymbol l => IsSymbol c => Cons l k b1 r => Cons l k b2 r1 => Cons c { | r } b3 v1 => Cons c { | r1 } b3 v2 => p { | r } { | r1 } -> p [ | v1 ] [ | v2 ]
dispatchedOn w = focusCase @c (dispatched @l w)
