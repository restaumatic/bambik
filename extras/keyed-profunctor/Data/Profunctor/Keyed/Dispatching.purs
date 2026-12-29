-- | The **keyed dispatch**: the `][` member of the keyed square, `Choice`'s
-- | analogue over a runtime key — items fed one at a time, each reaching
-- | the item its key names, that item's emissions leaving
-- | as they come. Where `Choice` dispatches one *static* case to the one
-- | component owning it, this dispatches one *runtime* case: an unknown key
-- | builds a new item (a new case, not an error), a known key
-- | re-feeds its item.
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the item's row, the item typed at its whole row on both
-- | sides, the key re-set on every emission from the fed row.
-- |
-- | ## Laws
-- |
-- |   * **identity** — `dispatching identity ≈ identity`.
-- |   * **naturality** — `dispatching (dimap f g p) ≈ dimap (map f) (map g)
-- |     (dispatching p)`.
-- |   * **singleton** — fed one key only, `dispatching p ≈ second p`.
-- |   * **one item per key** — a known key reaches the item its first
-- |     appearance built; an unknown key builds a new one.
-- |   * **no forgetting** — absence of a key is no signal, so no item
-- |     is ever removed.
-- |
-- | ## Forms
-- |
-- | `dispatched @l`, `dispatchedOn @l @c` and `dispatchedOf @l proj`
-- | (`Data.Profunctor.Keyed`, *The forms*), each described at its
-- | definition.
-- |
-- | ## The instance
-- |
-- | The instance is `PUI`'s: it holds a generic `Hosting m
-- | =>` instance, one registration per key value, never detached or
-- | restacked.
module Data.Profunctor.Keyed.Dispatching
  ( class Dispatching
  , dispatching
  , dispatched
  , dispatchedOn
  , dispatchedOf
  ) where

import Prelude

import Data.Profunctor (class Profunctor, dimap, lcmap)
import Data.Profunctor.Keyed (beside, keyRestored, keyed)
import Data.Profunctor.Row (class RecordToRecord, class VariantToVariant, focusCase)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple)
import Prim.Row (class Cons)

-- | The class primitive: one item per key value, riding beside its key,
-- | and each emission leaving beside the key it was fed under. Instances
-- | implement this; the label form is `dispatched @l`.
class Profunctor p <= Dispatching p where
  dispatching :: forall k a b. Ord k => p a b -> p (Tuple k a) (Tuple k b)

-- | One item per value of the item's identity field `l`, the item
-- | typed at its whole row on both sides and the key re-set from the input
-- | on every emission.
dispatched :: forall @l r r1 p k b1 b2. Dispatching p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => p { | r } { | r1 } -> p { | r } { | r1 }
dispatched w = withStructuralOrd @k (dimap (keyed @l) (keyRestored @l) (dispatching w))

-- | `dispatched` for an item arriving as case `c` of a variant, every
-- | other case passing: the case prism `focusCase @c`, the `][` merge
-- | beside `identity`, over the bare form.
dispatchedOn :: forall @l @c r r1 p k b1 b2 b3 v1 v2. Dispatching p => VariantToVariant p => IsSymbol l => IsSymbol c => Cons l k b1 r => Cons l k b2 r1 => Cons c { | r } b3 v1 => Cons c { | r1 } b3 v2 => p { | r } { | r1 } -> p [ | v1 ] [ | v2 ]
dispatchedOn w = focusCase @c (dispatched @l w)

-- | `dispatched` over a function of the fed value to one item: the item
-- | read off what was fed, whichever case it is, and what was fed passing
-- | on once its item has answered — the items' emissions stay inside,
-- | since an item a function made has no case to leave as
-- | (`w # dispatchedOf @"code" arrival`). `actedOf`'s sibling: the record
-- | merge beside `identity` carrying the fed value.
dispatchedOf :: forall @l r r1 p k b1 b2 a. Dispatching p => RecordToRecord p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => (a -> { | r }) -> p { | r } { | r1 } -> p a a
dispatchedOf f w = beside { fed: _ } (\fed _ -> fed.fed) (lcmap (f <<< _.fed) (dispatched @l w))
