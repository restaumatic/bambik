-- | The **accumulating collection**: the `]{` member of the keyed square,
-- | the `]{` strength's analogue over a runtime key — items fed one at a time,
-- | the array of every key's latest output emitted whole. A keyed Mealy
-- | machine: an unknown key appends an item, a known key re-feeds its
-- | item, and each item's emission replaces its place in the array. The
-- | output is a product over the keys seen so far, so it gates as
-- | `ArrayToArray`'s does.
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the item's row, re-set on every emission from the fed row, so
-- | each place in the array is its item's.
-- |
-- | ## Laws
-- |
-- |   * **nothing before a feed** — no emission before the first item,
-- |     so never `[]`.
-- |   * **singleton** — fed one key only, `itemToArray p` ≈ `p` beside its
-- |     key, each emission wrapped in a one-item array.
-- |   * **order** — items in first-appearance order; a known key's item's
-- |     emission replaces its place in the array.
-- |   * **gather gate** — the array is gated over the keys seen, as
-- |     `ArrayToArray`'s is, emitted whole from every item's last output. A feed
-- |     is one step, so over items that answer their feed (`}{`
-- |     components, by the `}{` laws) the array is emitted once per item
-- |     fed, whole.
-- |   * **append** — over the keys `A ⊎ B`, the `]{` merge of
-- |     `itemToArray p` over `A` and over `B`, their arrays end to end,
-- |     ⊑ `itemToArray p`, and agrees with it, up to the order of the
-- |     items, once a key of each part has been fed
-- |     (`Data.Profunctor.Keyed`, *The append law*): the merge waits for
-- |     both operands, the lift only for the keys seen.
-- |   * **no forgetting** — absence of a key is no signal; removal and
-- |     ordering stay upstream, in an array a `][` component builds.
-- |
-- | ## Forms
-- |
-- | `toArray @l`, `toArrayCase @l @c @t` and `toArrayOf @l @t
-- | proj` (`Data.Profunctor.Keyed`, *The forms*), each described at its
-- | definition.
module Data.Profunctor.Keyed.ItemToArray
  ( class ItemToArray
  , itemToArray
  , toArray
  , toArrayCase
  , toArrayOf
  ) where

import Prelude

import Data.Profunctor (class Profunctor, dimap)
import Data.Profunctor.Keyed (keyRestored, keyed)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple)
import Data.Variant (case_, on)
import Prim.Row (class Cons, class Lacks)
import Record (insert) as Record
import Type.Proxy (Proxy(..))

-- | The class primitive: items in one at a time, each beside its key,
-- | the keyed array of every key's latest output out. Instances implement
-- | this; the label form is `toArray @l`.
class Profunctor p <= ItemToArray p where
  itemToArray :: forall k a b. Ord k => p a b -> p (Tuple k a) (Array (Tuple k b))

-- | The accumulating collection keyed by the item's identity field `l`,
-- | the key re-set from the input on every emission.
toArray :: forall @l r r1 p k b1 b2. ItemToArray p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => p { | r } { | r1 } -> p { | r } (Array { | r1 })
toArray w = withStructuralOrd @k (dimap (keyed @l) (map (keyRestored @l)) (itemToArray w))

-- | `toArray` at rows: an item arrives as case `c` of a variant and
-- | the array leaves as field `t` of a record — the member's `]{` form,
-- | the `]{` operand with that case, closed to it and to that field
-- | like every `]{` operand of a merge
-- | (`w # toArrayCase @"code" @"Flight announced" @"board"`).
toArrayCase :: forall @l @c @t r r1 p k b1 b2 v o. ItemToArray p => IsSymbol l => IsSymbol c => IsSymbol t => Cons l k b1 r => Cons l k b2 r1 => Cons c { | r } () v => Cons t (Array { | r1 }) () o => Lacks t () => p { | r } { | r1 } -> p [ | v ] { | o }
toArrayCase = toArrayOf @l @t (case_ # on (Proxy @c) identity)

-- | `toArray` over a function of the fed value to one item: the item
-- | read off what was fed, whichever case it is, and the array leaving as
-- | field `t` of a record (`w # toArrayOf @"team" @"scores" goal`).
-- | `atArrayOf`'s sibling: what it emits was never written back, so it
-- | emits as the form at rows does.
toArrayOf :: forall @l @t r r1 p k b1 b2 a o. ItemToArray p => IsSymbol l => IsSymbol t => Cons l k b1 r => Cons l k b2 r1 => Cons t (Array { | r1 }) () o => Lacks t () => (a -> { | r }) -> p { | r } { | r1 } -> p a { | o }
toArrayOf f w = dimap f (\items -> Record.insert (Proxy @t) items {}) (toArray @l w)
