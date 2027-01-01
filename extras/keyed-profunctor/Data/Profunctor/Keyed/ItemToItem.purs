-- | The **keyed dispatch**: the `][` member of the keyed square, `Choice`'s
-- | analogue over a runtime key — items fed one at a time, each reaching
-- | the item its key names, that item's emissions leaving
-- | as they come. Where `Choice` dispatches one *static* case to the one
-- | component with it, this dispatches one *runtime* case: an unknown key
-- | builds a new item (a new case, not an error), a known key
-- | re-feeds its item.
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the item's row, the item typed at its whole row on both
-- | sides, the key re-set on every emission from the fed row.
-- |
-- | ## Laws
-- |
-- |   * **identity** — `itemToItem identity ≈ identity`.
-- |   * **naturality** — `itemToItem (dimap f g p) ≈ dimap (map f) (map g)
-- |     (itemToItem p)`.
-- |   * **singleton** — fed one key only, `itemToItem p ≈ second p`.
-- |   * **append** — over the keys `A ⊎ B`, `itemToItem p` ≈ the `][`
-- |     merge of `itemToItem p` over `A` and over `B`, an item reaching
-- |     the operand whose part holds its key (`Data.Profunctor.Keyed`,
-- |     *The append law*): the dispatch is the merge's.
-- |   * **one item per key** — a known key reaches the item its first
-- |     appearance built; an unknown key builds a new one.
-- |   * **no forgetting** — absence of a key is no signal, so no item
-- |     is ever removed.
-- |
-- | ## Forms
-- |
-- | `focusItem @l`, `focusItemCase @l @c` and `focusItemOf @l proj`
-- | (`Data.Profunctor.Keyed`, *The forms*), each described at its
-- | definition.
module Data.Profunctor.Keyed.ItemToItem
  ( class ItemToItem
  , itemToItem
  , focusItem
  , focusItemCase
  , focusItemOf
  ) where

import Prelude

import Data.Profunctor (class Profunctor, dimap, lcmap)
import Data.Profunctor.Keyed (keyRestored, keyed, passing)
import Data.Profunctor.Row (class RecordToRecord, class VariantToVariant, focusCase)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple)
import Prim.Row (class Cons)

-- | The class primitive: one item per key value, riding beside its key,
-- | and each emission leaving beside the key it was fed under. Instances
-- | implement this; the label form is `focusItem @l`.
class Profunctor p <= ItemToItem p where
  itemToItem :: forall k a b. Ord k => p a b -> p (Tuple k a) (Tuple k b)

-- | One item per value of the item's identity field `l`, the item
-- | typed at its whole row on both sides and the key re-set from the input
-- | on every emission.
focusItem :: forall @l r r1 p k b1 b2. ItemToItem p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => p { | r } { | r1 } -> p { | r } { | r1 }
focusItem w = withStructuralOrd @k (dimap (keyed @l) (keyRestored @l) (itemToItem w))

-- | `focusItem` for an item arriving as case `c` of a variant, every
-- | other case passing: the case prism `focusCase @c`, the `][` merge
-- | beside `identity`, over the bare form.
focusItemCase :: forall @l @c r r1 p k b1 b2 b3 v1 v2. Category p => ItemToItem p => VariantToVariant p => IsSymbol l => IsSymbol c => Cons l k b1 r => Cons l k b2 r1 => Cons c { | r } b3 v1 => Cons c { | r1 } b3 v2 => p { | r } { | r1 } -> p [ | v1 ] [ | v2 ]
focusItemCase w = focusCase @c (focusItem @l w)

-- | `focusItem` over a function of the fed value to one item: the item
-- | read off what was fed, whichever case it is, and what was fed passing
-- | on once its item has answered — the items' emissions stay inside,
-- | since an item a function made has no case to leave as
-- | (`w # focusItemOf @"code" arrival`). `focusArrayOf`'s sibling: the record
-- | merge beside `identity` carrying the fed value.
focusItemOf :: forall @l r r1 p k b1 b2 a. Category p => ItemToItem p => RecordToRecord p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => (a -> { | r }) -> p { | r } { | r1 } -> p a a
focusItemOf f w = passing (lcmap f (focusItem @l w))
