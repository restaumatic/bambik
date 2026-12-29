-- | The shared floor of the **keyed square** — what every keyed shape's
-- | module (`Data.Profunctor.Keyed.*`) stands on, as `Data.Profunctor.Row`
-- | is the floor of the row shapes.
-- |
-- | ## The square
-- |
-- | A pair of tensors — `⊗` on the input, `⊕` on the output, each `×` or
-- | `+` — fixes a strength, `p a b -> p (a ⊗ c) (b ⊕ c)`, a row merge
-- | (`Data.Profunctor.Row.*`) and a **keyed lift**, the strength's analogue
-- | over a runtime key:
-- |
-- |     p a b -> p (⊗ₖ a) (⊕ₖ b)
-- |
-- | The `×`-power over the keys is the keyed array, `Array (Tuple k a)`:
-- | every key's value at once. The `+`-power is one keyed item,
-- | `Tuple k a`: one key's value at a time. So the four members are one
-- | formula read at four tensor pairs, each a minimal **unary** class
-- | primitive:
-- |
-- | | Shape | Strength | Class | Primitive |
-- | | --- | --- | --- | --- |
-- | | `}{` | `Strong` | `Acting` | `acting :: p a b -> p (Array (Tuple k a)) (Array (Tuple k b))` |
-- | | `][` | `Choice` | `Dispatching` | `dispatching :: p a b -> p (Tuple k a) (Tuple k b)` |
-- | | `}[` | `Resolving` | `Gathering` | `gathering :: p a b -> p (Array (Tuple k a)) (Tuple k b)` |
-- | | `]{` | `Retaining` | `Accumulating` | `accumulating :: p a b -> p (Tuple k a) (Array (Tuple k b))` |
-- |
-- | What a side's tensor decides is the same at every member. A `×` input
-- | is the whole key set, so it is **reconciled**: survivors re-fed in
-- | place, entrants built, leavers removed. A `+` input is one key, so an
-- | unknown key builds an item, a known key re-feeds it, and absence is
-- | no signal — nothing is ever removed. A `×` output is a product over
-- | the keys, so it **gates** as a record output does, over keys
-- | supplied at runtime (on `PUI`, the record gate, `PUI`'s header). A
-- | `+` output is one item's emission, **passed** as it comes.
-- |
-- | `Array = μ x. 1 + a × x` is one `μ` past the rows, so the square stands
-- | beside the row shapes, not under them: its own package,
-- | `extras/keyed-profunctor`, imports from the row package only
-- | `Data.Profunctor.Row`'s two diagonal merges, for the stored forms
-- | (below).
-- |
-- | ## Rows
-- |
-- | The primitives are typed at arrays and keyed items, which are no rows:
-- | a row is a record or a variant. A member is a component of its shape,
-- | and an operand of that shape's merge, in the form that puts **the
-- | array in a field of a record and the item in a case of a variant**:
-- |
-- | | Member | At rows | Fed | Emits |
-- | | --- | --- | --- | --- |
-- | | `Acting` | `actedAt @l @t` | a record, the array at `t` | that record, the array at `t` |
-- | | `Gathering` | `gatheredAt @l @t` | a record, the array at `t` | a variant, an item's case |
-- | | `Dispatching` | `dispatchedOn @l @c` | a variant, the item as `c` | that variant, the item as `c` |
-- | | `Accumulating` | `accumulatedOn @l @c @t` | a variant, the item as `c` | a record, the array at `t` |
-- |
-- | The forms over a projection of a record (`actedOf`, `actedWithin`,
-- | `gatheredOf`) are at rows too: the array is read off the row and
-- | never travels. The bare forms and the two projected forms that emit
-- | an item or an array (`dispatchedOf`, `accumulatedOf`) are not; they
-- | are what the forms at rows are written over, and `acted` alone is
-- | written by itself, as the content of a component that holds the
-- | array's field.
-- |
-- | ## The key
-- |
-- | **A materialized identity field of the row** (guardrails L9): a label
-- | form names the field (`acted @"id"`) and no envelope is written. `Ord
-- | k` is an instance's Map-indexing requirement — identity semantics
-- | remain equality — supplied structurally by the label forms
-- | (`Data.Profunctor.Keyed.Structural`), so no instance is demanded of the
-- | key's type. Keys must be unique; a key may be a value the item
-- | itself uses, but identity is never read back from what an item
-- | produces.
-- |
-- | In the class primitives the key rides **beside** the item, in a
-- | `Tuple`, out of the item's reach. The label forms are `dimap`s over
-- | the primitives with the two functions this module holds: `keyed @l`
-- | pairs a row with its field `l` on the way in, `keyRestored @l` writes
-- | the key back over field `l` of an emission on the way out — whatever
-- | the item emitted there is replaced. Law: `keyRestored @l (keyed @l
-- | r) = r`.
-- |
-- | ## The forms
-- |
-- | Three per member, so the twelve words read alike: the **bare** word
-- | over the item typed at its whole row (`acted @l`, `dispatched @l`,
-- | `gathered @l`, `accumulated @l`); `…Of @l proj` over a projection of
-- | the fed value — `lcmap proj` over the bare form, except `actedOf`,
-- | whose array has nowhere to be written back, which is the record merge
-- | beside `identity` carrying the fed value and so passes the fed value
-- | on where `dispatchedOf` emits the item and `accumulatedOf` the array;
-- | and the **stored**
-- | form, `…At @l @t` over an array the fed row holds at field `t` for a
-- | `×` input (`actedAt`, `gatheredAt`), `…On @l @c` over the case `c` an
-- | item arrives in for a `+` input (`dispatchedOn`, `accumulatedOn`).
-- | `Acting` alone has a fourth, since only an array output can be written
-- | back: `actedWithin @l @t select`, each emission landed where its key is
-- | stored.
-- |
-- | Each member's module carries its class, its laws and its forms; the
-- | instances are `PUI`'s. A stored form that keeps the rest of what
-- | it was fed is its strength over the bare form, and the strength is
-- | the diagonal merge beside `identity`, so those forms ask for the merge
-- | class (`actedAt` is `focusField`, `dispatchedOn` `focusCase`,
-- | `actedOf` and `actedWithin` the record
-- | merge beside `identity` carrying the fed value); every other one is
-- | a plain `lcmap`, and no keyed module asks for `Strong` or `Choice`.
module Data.Profunctor.Keyed
  ( keyed
  , keyRestored
  ) where

import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple(..))
import Prim.Row (class Cons)
import Record (get, set) as Record
import Type.Proxy (Proxy(..))

-- | A row beside its identity field `l`: the input half of every label
-- | form.
keyed :: forall @l k b r. IsSymbol l => Cons l k b r => { | r } -> Tuple k { | r }
keyed r = Tuple (Record.get (Proxy @l) r) r

-- | The key written back over field `l` of an emission: the output half
-- | of the label forms whose output is the item's row.
keyRestored :: forall @l k b r. IsSymbol l => Cons l k b r => Tuple k { | r } -> { | r }
keyRestored (Tuple k out) = Record.set (Proxy @l) k out
