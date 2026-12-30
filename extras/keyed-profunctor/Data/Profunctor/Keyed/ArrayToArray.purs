-- | The **container action**: the `}{` member of the keyed square,
-- | `Strong`'s analogue over a runtime key — the array fed whole, each
-- | item fed its own row, the array of every item's latest output
-- | emitted whole. It lifts a component over a container of its focus,
-- | `p a b -> p (F a) (F b)`, at `F = Array = μ x. 1 + a × x`. Its *type*
-- | is the closure of `Strong` and `Choice` under `μ` (the profunctor
-- | traversal, Jaskelioff–O'Connor), so it is not a fifth merge shape; the
-- | keyed, retaining semantics is structure of `p` beyond that closure —
-- | a derived traversal would rebuild per feed where this reconciles
-- | (the functorial action along partial injections of key sets).
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the item's row, the item typed at its whole row on both
-- | sides, the key re-set on every emission from the fed row.
-- |
-- | ## Laws
-- |
-- | The `Array b` output side is a product, so it gates as a record
-- | output does (on `PUI`, the record gate, `PUI`'s header).
-- |
-- |   * **empty** — fed `[]`, emits `[]` (the inhabited nullary of the `μ`;
-- |     no starvation). No emission *before* the first feed: `[]` is not the
-- |     only `Array b`, so emitting it before any feed would fabricate
-- |     a value (contrast `{}`, the only value there is, which
-- |     `identity @{}` may emit freely — it says nothing).
-- |   * **singleton** — fed `[a]`, behaves as the item fed `a` and emits
-- |     `[b]` per item emission `b` (yanking at the container).
-- |   * **gather gate** — the array is gated over the keys fed, emitted
-- |     whole from every item's last output. A feed is one step: a
-- |     reconcile whose items answer their feed emits once, whole.
-- |   * **identity follows key** — re-feeding a surviving key reuses its
-- |     item; permuting keys reorders without rebuilding.
-- |   * **identity** — `focusArray @l identity ≈ identity` at `Array` (items
-- |     are `identity`, so every fed array gathers whole immediately).
-- |     Composition is deliberately **not** preserved:
-- |     `focusArray @l (p >>> q) ≠ focusArray @l p >>> focusArray @l q` in general —
-- |     the right side gathers twice and re-feeds every `q`-item per
-- |     `p`-item emission — so lift a whole sequence of components, not
-- |     each component in it.
-- |
-- | ## Forms
-- |
-- | `focusArray @l`, `focusArrayOf @l proj`, `focusArrayField @l @t`, and this member's own
-- | `focusArrayWithin @l @t select` (each described at its definition). The
-- | three that read the fed value are **one form over `focusArray`** — the
-- | `}{` merge of `focusArray` with `identity` carrying the fed value — set
-- | apart by how they write back, the three ways a derived array is
-- | written back to its base: `focusArrayOf` writes nothing back (`const`: the array
-- | is derived and has no base), `focusArrayField` writes the array back whole
-- | (`focusField`: the array is the base), `focusArrayWithin` writes each row
-- | back by its key (the array is a selection of the base).
-- |
-- | ## The instance
-- |
-- | The instance is `PUI`'s: it holds the shared keyed reconciler
-- | and a generic `Hosting m =>` instance. The gather gate is
-- | `PUI`'s record gate over the fed keys, written out in `PUI`'s
-- | `focusArrayWith`; its laws over every script to a bound are
-- | test/Exhaustive.purs.
module Data.Profunctor.Keyed.ArrayToArray
  ( class ArrayToArray
  , arrayToArray
  , focusArray
  , focusArrayOf
  , focusArrayField
  , focusArrayWithin
  ) where

import Prelude

import Data.Map (fromFoldable, lookup) as Map
import Data.Maybe (fromMaybe)
import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Profunctor.Keyed (keyRestored, keyed, passing)
import Data.Profunctor.Row (class RecordToRecord, focusField, recordToRecord, toField)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple)
import Prim.Row (class Cons)
import Record (get, modify) as Record
import Type.Proxy (Proxy(..))

-- | The class primitive: lift a component over the keyed `Array`
-- | container, every item riding beside its key. The item never sees
-- | the key, so it cannot forge it. Instances implement this; the label
-- | form is `focusArray @l`.
class Profunctor p <= ArrayToArray p where
  arrayToArray :: forall k a b. Ord k => p a b -> p (Array (Tuple k a)) (Array (Tuple k b))

-- | The container action keyed by the item's identity field `l`, the
-- | item typed at its whole row on both sides and the key re-set from
-- | the input on every emission. Written trailing: `row # focusArray @"id"`.
focusArray :: forall @l r r1 p k b1 b2. ArrayToArray p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => p { | r } { | r1 } -> p (Array { | r }) (Array { | r1 })
focusArray w = withStructuralOrd @k (dimap (map (keyed @l)) (map (keyRestored @l)) (arrayToArray w))

-- | `focusArray` over a projection of the fed value: the record merge beside
-- | `identity` carrying the fed value, so the items' gathered emissions
-- | stay inside and the fed value passes on once the array is emitted
-- | (`w # focusArrayOf @"id" rowsOf`). A projected array is
-- | derived, with nothing to write back to; an array the fed row holds
-- | is `focusArrayField`.
focusArrayOf :: forall @l r r1 p k b1 b2 a. Category p => ArrayToArray p => RecordToRecord p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => (a -> Array { | r }) -> p { | r } { | r1 } -> p a a
focusArrayOf f w = passing (lcmap f (focusArray @l w))

-- | `focusArray` over an array the fed row holds: keyed by field `l` of each
-- | item, the array field `t` of the fed row, both named by label
-- | (`w # focusArrayField @"id" @"Setlist"`), the rest of the row carried —
-- | `focusField @t` over the bare form.
focusArrayField :: forall @l @t p k b1 b2 b3 r1 r2 r3 r. Category p => ArrayToArray p => RecordToRecord p => IsSymbol l => IsSymbol t => Cons l k b1 r1 => Cons l k b2 r2 => Cons t (Array { | r1 }) b3 r3 => Cons t (Array { | r2 }) b3 r => p { | r1 } { | r2 } -> p { | r3 } { | r }
focusArrayField w = focusField @t (focusArray @l w)


-- | `focusArray` over a **selection** of an array the fed row holds: the rows
-- | `select` picks from field `t` of the fed row are the items, keyed
-- | by their field `l`, and every emission is written back **where its key
-- | is stored** — the rows of `t` carrying the emitted keys replaced, the
-- | others and the rest of the fed row kept: the selection read, rows
-- | landed by key, over the bare form. An
-- | item's emission therefore reaches the stored array through a
-- | filter, a sort or a pick (`w # focusArrayWithin @"title" @"movies"
-- | visibleMovies`, `w # focusArrayWithin @"id" @"contacts" pickedContact`).
-- |
-- | `select` chooses and orders rows **of `t`**; it cannot reshape one
-- | (the item is typed at the stored row) and must not invent one: an
-- | emitted row whose key `t` does not hold has no place to land and is
-- | not written. Laws:
-- |
-- |   * **identity** — `focusArrayWithin @l @t select identity ≈ identity`: rows
-- |     written back unchanged are the row fed (GetPut).
-- |   * **landing** — an item's emission replaces, in `t`, the row of
-- |     its key and nothing else; its key is the fed one, unforgeable.
-- |   * **agreement** — `focusArrayWithin @l @t (get t) ≈ focusArrayField @l @t` over
-- |     one item row: the whole array selected is the array stored.
-- |
-- | PutGet is the selection's to keep: an emission that takes its row out
-- | of `select` lands, and the next feed drops the item — the row has
-- | left the selection, as a row whose flag is cleared leaves a filter
-- | on that flag.
focusArrayWithin
  :: forall @l @t p k b1 b2 r1 r
   . Category p
   => ArrayToArray p
  => RecordToRecord p
  => IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons t (Array { | r1 }) b2 r
  => ({ | r } -> Array { | r1 })
  -> p { | r1 } { | r1 }
  -> p { | r } { | r }
focusArrayWithin select w = rmap (\o -> landed o.fed o.focus) $ recordToRecord
  (toField @"focus" (lcmap select (focusArray @l w)))
  (toField @"fed" identity)
  where
  landed :: { | r } -> Array { | r1 } -> { | r }
  landed fed emitted = withStructuralOrd @k
    ( let
        byKey = Map.fromFoldable (map (keyed @l) emitted)
      in
        Record.modify (Proxy @t) (map \stored -> fromMaybe stored (Map.lookup (Record.get (Proxy @l) stored) byKey)) fed
    )
