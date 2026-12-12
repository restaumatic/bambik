-- | The **container action**: the `×→×` member of the keyed square,
-- | `Strong`'s analogue over a runtime key — the array fed whole, each
-- | element fed its own row, the array of every element's latest output
-- | released whole. It lifts a component over a container of its focus,
-- | `p a b -> p (F a) (F b)`, at `F = Array = μ x. 1 + a × x`. Its *type*
-- | is the closure of `Strong` and `Choice` under `μ` (the profunctor
-- | traversal, Jaskelioff–O'Connor), so it is not a fifth merge shape; the
-- | keyed, retaining semantics is carrier structure beyond that closure —
-- | a derived traversal would rebuild per feed where this reconciles
-- | (the functorial action along partial injections of key sets).
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the element's row, the element typed at its whole row on both
-- | sides, the key re-set on every emission from the fed row.
-- |
-- | ## Laws
-- |
-- | The `Array b` output side is a product, so, like the record merges'
-- | output, it gates.
-- |
-- |   * **empty** — fed `[]`, emits `[]` (the inhabited nullary of the `μ`;
-- |     no starvation). No emission *before* the first feed: `[]` is not the
-- |     only `Array b`, so announcing it at registration would fabricate
-- |     knowledge (contrast `{}`, the only value there is, which the wire
-- |     `identity @{}` may echo freely — it says nothing).
-- |   * **singleton** — fed `[a]`, behaves as the element fed `a` and emits
-- |     `[b]` per element emission `b` (yanking at the container).
-- |   * **gather gate** — `Array b` is withheld until *every* element has
-- |     emitted at least once; thereafter any element emission re-emits the
-- |     whole array from retained last outputs. A feed is one step: a
-- |     reconcile whose elements echo gathers once, whole.
-- |   * **identity follows key** — re-feeding a surviving key reuses its
-- |     instance; permuting keys reorders without rebuilding.
-- |   * **wire** — `acted @l identity ≈ identity` at `Array` (elements are
-- |     echo wires, so every fed array gathers whole immediately).
-- |     Composition is deliberately **not** preserved:
-- |     `acted @l (p >>> q) ≠ acted @l p >>> acted @l q` in general —
-- |     the right side gathers twice and re-feeds every `q`-element per
-- |     `p`-element emission — so lift whole element pipelines, not stages.
-- |
-- | ## Forms
-- |
-- | `acted @l`, `actedOf @l proj`, `actedAt @l @t`, and this member's own
-- | `actedWithin @l @t select` (each described at its definition). The
-- | three that read the fed value are **one lens over `acted`** — the
-- | `×→×` merge of `acted` with the wire carrying the fed value — told
-- | apart by their setter — the three answers to the view-update problem:
-- | `actedOf` writes nothing back (`const`: a derived array is a view with
-- | no base), `actedAt` writes the array back whole (`focusField`: the view is
-- | the base), `actedWithin` writes each row back by its key (the view is
-- | a selection of the base).
-- |
-- | ## The carrier
-- |
-- | The instance is the carrier's: `PUI` holds the shared keyed reconciler
-- | and a generic `Hosting m node =>` instance. The gather gate is the
-- | record merges' knowledge gate with the labels supplied at runtime —
-- | written out in `PUI`'s `actedWith` over the fed keys, rekeyed per
-- | feed, the empty law its zero-participant release; its laws over every
-- | script to a bound are test/Exhaustive.purs.
module Data.Profunctor.Keyed.Acting
  ( class Acting
  , acting
  , acted
  , actedOf
  , actedAt
  , actedWithin
  ) where

import Prelude

import Data.Map (fromFoldable, lookup) as Map
import Data.Maybe (fromMaybe)
import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Profunctor.Keyed (keyRestored, keyed)
import Data.Profunctor.Row (class RecordToRecord, focusField, recordToRecord)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple)
import Prim.Row (class Cons)
import Record (get, modify) as Record
import Type.Proxy (Proxy(..))

-- | The class primitive: lift a UI component over the keyed `Array`
-- | container, every element riding beside its key. The element never sees
-- | the key, so it cannot forge it. Carriers implement this; the vocabulary
-- | form is `acted @l`.
class Profunctor p <= Acting p where
  acting :: forall k a b. Ord k => p a b -> p (Array (Tuple k a)) (Array (Tuple k b))

-- | The container action keyed by the element's identity field `l`, the
-- | element typed at its whole row on both sides and the key re-set from
-- | the input on every emission. Written trailing: `row # acted @"id"`.
acted :: forall @l r r1 p k b1 b2. Acting p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => p { | r } { | r1 } -> p (Array { | r }) (Array { | r1 })
acted w = withStructuralOrd @k (dimap (map (keyed @l)) (map (keyRestored @l)) (acting w))

-- | `acted` over a projection of the fed value — the **list of displays**:
-- | the lens whose getter is the projection and whose setter keeps the
-- | value fed, so the elements' gathered releases stay inside and the fed
-- | value passes on once the gate releases (`ul $ item # actedOf @"id"
-- | rowsOf`). A projected array is a view with nothing to write back; an
-- | array the model stores is `actedAt`.
actedOf :: forall @l r r1 p k b1 b2 a. Acting p => RecordToRecord p => IsSymbol l => Cons l k b1 r => Cons l k b2 r1 => (a -> Array { | r }) -> p { | r } { | r1 } -> p a a
actedOf f w = beside { fed: _ } (\fed _ -> fed.fed) (lcmap (f <<< _.fed) (acted @l w))

-- | `acted` over an array the model stores: keyed by field `l` of each
-- | element, the array field `t` of the fed row, both named by label
-- | (`item # actedAt @"id" @"Setlist"`), the rest of the row carried —
-- | `focusField @t` over the bare form. The MDC vocabularies'
-- | `group @t` does the same lift with its card and heading.
actedAt :: forall @l @t p k b1 b2 b3 r1 r2 r3 r. Acting p => RecordToRecord p => IsSymbol l => IsSymbol t => Cons l k b1 r1 => Cons l k b2 r2 => Cons t (Array { | r1 }) b3 r3 => Cons t (Array { | r2 }) b3 r => p { | r1 } { | r2 } -> p { | r3 } { | r }
actedAt w = focusField @t (acted @l w)


-- | `acted` over a **selection** of an array the model stores: the rows
-- | `select` picks from field `t` of the fed row are the elements, keyed
-- | by their field `l`, and every release is written back **where its key
-- | is stored** — the rows of `t` carrying the released keys replaced, the
-- | others and the rest of the fed row kept: the lens whose getter is the
-- | selection and whose setter lands rows by key, over the bare form. An
-- | editor's edit therefore reaches the stored array through a filter, a
-- | sort or a pick (`row # actedWithin @"title" @"movies" visibleMovies`,
-- | movie-browser; `form # actedWithin @"id" @"contacts" pickedContact`,
-- | contacts).
-- |
-- | `select` chooses and orders rows **of `t`**; it cannot reshape one
-- | (the element is typed at the stored row) and must not invent one: a
-- | released row whose key `t` does not hold has no place to land and is
-- | not written. Laws:
-- |
-- |   * **wire** — `actedWithin @l @t select identity ≈ identity`: rows
-- |     written back unchanged are the row fed (the lens's GetPut).
-- |   * **landing** — an element's release replaces, in `t`, the row of
-- |     its key and nothing else; its key is the fed one, unforgeable.
-- |   * **agreement** — `actedWithin @l @t (get t) ≈ actedAt @l @t` over
-- |     one element row: the whole array selected is the array stored.
-- |
-- | PutGet is the selection's to keep: an edit that takes its row out of
-- | `select` lands, and the next feed drops the element — the row left
-- | the view, as a favourite unstarred leaves the favourites.
actedWithin
  :: forall @l @t p k b1 b2 r1 r
   . Acting p
  => RecordToRecord p
  => IsSymbol l
  => IsSymbol t
  => Cons l k b1 r1
  => Cons t (Array { | r1 }) b2 r
  => ({ | r } -> Array { | r1 })
  -> p { | r1 } { | r1 }
  -> p { | r } { | r }
actedWithin select w = beside identity landed (lcmap select (acted @l w))
  where
  landed :: { | r } -> Array { | r1 } -> { | r }
  landed fed released = withStructuralOrd @k
    ( let
        byKey = Map.fromFoldable (map (keyed @l) released)
      in
        Record.modify (Proxy @t) (map \stored -> fromMaybe stored (Map.lookup (Record.get (Proxy @l) stored) byKey)) fed
    )

-- The fed value beside a component reading it, as a record row so the
-- merge can carry it: the component owns `focus`, the wire owns `fed`,
-- and the release puts the two back together.
beside :: forall p s r b t. RecordToRecord p => (s -> { | r }) -> ({ | r } -> b -> t) -> p { | r } b -> p s t
beside box put w = dimap box (\o -> put o.fed o.focus) $ recordToRecord
  (rmap { focus: _ } w)
  (rmap { fed: _ } identity)
