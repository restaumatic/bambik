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
-- | | `}{` | `p (a × c) (b × c)` | `ArrayToArray` | `arrayToArray :: p a b -> p (Array (Tuple k a)) (Array (Tuple k b))` |
-- | | `][` | `p (a + c) (b + c)` | `ItemToItem` | `itemToItem :: p a b -> p (Tuple k a) (Tuple k b)` |
-- | | `}[` | `p (a × c) (b + c)` | `ArrayToItem` | `arrayToItem :: p a b -> p (Array (Tuple k a)) (Tuple k b)` |
-- | | `]{` | `p (a + c) (b × c)` | `ItemToArray` | `itemToArray :: p a b -> p (Tuple k a) (Array (Tuple k b))` |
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
-- | `Data.Profunctor.Row`'s two diagonal merges and one-sided words, for
-- | the forms at rows (*The forms*, below).
-- |
-- | ## The key
-- |
-- | **A materialized identity field of the row** (guardrails L9): a label
-- | form names the field (`focusArray @"id"`) and no envelope is written. `Ord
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
-- | The primitives are typed at arrays and keyed items, which are no rows:
-- | a row is a record or a variant. Each member has three label forms,
-- | one per way it meets what it is fed:
-- |
-- | | Member | Bare | At rows, by label | Over a function |
-- | | --- | --- | --- | --- |
-- | | `ArrayToArray` `}{` | `focusArray @l` | `focusArrayField @l @t` | `focusArrayOf @l proj` |
-- | | `ArrayToItem` `}[` | `atArray @l` | `atArrayField @l @t @n` | `atArrayOf @l @n proj` |
-- | | `ItemToItem` `][` | `focusItem @l` | `focusItemCase @l @c` | `focusItemOf @l proj` |
-- | | `ItemToArray` `]{` | `toArray @l` | `toArrayCase @l @c @t` | `toArrayOf @l @t proj` |
-- |
-- | The **bare** form is over the primitive, the item typed at its whole
-- | row; its array or item is on the wire itself, so it is at no row.
-- |
-- | The form **at rows** puts the array in a field of a record and the
-- | item in a case of a variant, each named by label. There the member is
-- | a component of its shape and an operand of that shape's merge: an
-- | array fed is field `t` of the record fed, an item fed is case `c` of
-- | the variant fed, an array emitted is field `t` of a record and an item
-- | emitted is a case. `ArrayToItem` is the one member fed a record that
-- | emits a variant, so its cases would leave the record behind: each
-- | carries the record fed with the item's payload under field `n`
-- | (`Data.Variant.Distribute`'s `distribute`), in both of its forms at rows.
-- |
-- | The form **over a function** reads the array, or the item, off
-- | whatever is fed. A function gives nowhere to write back to, and the
-- | two diagonals differ from the two mixed members in what that means.
-- | A diagonal member (`ArrayToArray`, `ItemToItem`) would write its output
-- | back where its input came from, so under a function its items'
-- | emissions stay inside and **what was fed passes on**: the record
-- | merge beside `identity` carrying the fed value (`passing`). A mixed
-- | member (`ArrayToItem`, `ItemToArray`) never wrote back, so it **emits
-- | as its form at rows does**: an item's case, the array as field `t`.
-- |
-- | `ArrayToArray` alone has a fourth, since only an array output can be
-- | written back row by row: `focusArrayWithin @l @t select`, the form at rows
-- | over a selection of the stored array, each emission landed where its
-- | key is stored (`focusArrayWithin @l @t (get t) ≈ focusArrayField @l @t`).
-- |
-- | Each member's module carries its class, its laws and its forms; the
-- | instances are `PUI`'s. A form that keeps the rest of what it was fed
-- | is its strength over the bare form, and the strength is the diagonal
-- | merge beside `identity`, so those forms ask for the merge class
-- | (`focusArrayField` is `focusField`, `focusItemCase` `focusCase`, `focusArrayOf`,
-- | `focusArrayWithin` and `focusItemOf` the record merge carrying the fed
-- | value, and `atArrayOf` and `atArrayField` that merge and `distribute`); every other one
-- | is a plain `dimap`, and no keyed module asks for `Strong` or
-- | `Choice`.
module Data.Profunctor.Keyed
  ( keyed
  , keyRestored
  , passing
  ) where


import Control.Category (class Category, identity)
import Data.Function (($))
import Data.Profunctor (dimap, lcmap)
import Data.Profunctor.Row (class RecordToRecord, recordToRecord, toField)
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

-- | A component run beside the value it is fed, that value **passing**
-- | on once the component has answered: the `}{` merge beside its
-- | residual operand at any fed value, boxed as a row so the merge can carry it. What the
-- | diagonal members' forms over a function are written with: there is
-- | nowhere to write back to, so what was fed is what passes on.
passing :: forall p a b. Category p => RecordToRecord p => p a b -> p a a
passing w = dimap { fed: _ } _.fed.fed $ recordToRecord
  (toField @"focus" (lcmap _.fed w))
  (toField @"fed" identity)
