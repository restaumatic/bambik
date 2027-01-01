-- | The **gathering collection**: the `}[` member of the keyed square,
-- | the `}[` strength's analogue over a runtime key — the array fed whole, each
-- | item fed its own row, every item's emission leaving on the one
-- | shared output as it happens. It shares `ArrayToArray`'s keyed, retaining
-- | reconciliation (survivors re-fed in place, entrants built, leavers
-- | removed), so an item emitting cases is kept across feeds; what
-- | differs is the output side, a variant, which no gate can wait on.
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the item's row. The class primitive forwards each emission
-- | beside its item's key; the label form drops it, the output being
-- | an emission and not the item's row, so there is no key field to
-- | re-set.
-- |
-- | ## Laws
-- |
-- |   * **empty** — fed `[]`, nothing: there is no emission to fabricate.
-- |   * **singleton** — fed `[a]`, behaves as the item fed `a`.
-- |   * **passing** — each item's emission is passed on at once, untagged
-- |     and ungated; nothing is retained.
-- |   * **no answer of its own** — a feed emits nothing where no item
-- |     does: what an item emits on a feed is its own protocol.
-- |     There is no identity law: `arrayToItem identity` would
-- |     emit every survivor on every feed, a repeated array included,
-- |     breaking the items' own protocol — not a law, since laws 1–2 owe
-- |     nothing at `}[`.
-- |   * **append** — over the keys `A ⊎ B`, `arrayToItem p` ≈ the `}[`
-- |     merge of `arrayToItem p` over `A` and over `B`
-- |     (`Data.Profunctor.Keyed`, *The append law*): passing is the
-- |     merge's.
-- |   * **monotonicity** — `p ⊑ p'` implies `arrayToItem p ⊑ arrayToItem p'`.
-- |
-- | ## Forms
-- |
-- | `atArray @l`, `atArrayField @l @t @n` and `atArrayOf @l @n proj`
-- | (`Data.Profunctor.Keyed`, *The forms*), each described at its
-- | definition. The last two nest an item's payload in the record fed,
-- | under field `n`.
module Data.Profunctor.Keyed.ArrayToItem
  ( class ArrayToItem
  , arrayToItem
  , atArray
  , atArrayOf
  , atArrayField
  , atArrayNested
  ) where

import Prelude

import Data.Newtype (class Newtype, unwrap)
import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Profunctor.Keyed (keyed)
import Data.Profunctor.Row (class RecordToRecord, recordToRecord, toField)
import Data.Variant.Distribute (class Distributed, distribute)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple, snd)
import Prim.Row (class Cons)
import Prim.RowList (class RowToList)
import Record (get) as Record
import Type.Proxy (Proxy(..))

-- | The class primitive: the keyed array in, each item's emission out
-- | beside its item's key. Instances implement this; the label form
-- | is `atArray @l`.
class Profunctor p <= ArrayToItem p where
  arrayToItem :: forall k a b. Ord k => p a b -> p (Array (Tuple k a)) (Tuple k b)

-- | The gathering collection keyed by the item's identity field `l`.
atArray :: forall @l r p k b v. ArrayToItem p => IsSymbol l => Cons l k b r => p { | r } [ | v ] -> p (Array { | r }) [ | v ]
atArray w = withStructuralOrd @k (dimap (map (keyed @l)) snd (arrayToItem w))

-- | `atArray` over a function of the fed record to the array, keyed by
-- | field `l` of its items: each case an item emits leaves under its own
-- | label, carrying the record the collection was fed with the item's
-- | payload under field `n` (`w # atArrayOf @"id" @"item" items`: a case
-- | `c` that `w` emits with its own row leaves as `[ c :: { item :: { | e }
-- | | r } ]`). An item is fed its own row and emits with it; the
-- | collection is where the record the whole collection was fed joins it
-- | (the record merge beside `identity`, then `Data.Variant.Distribute`'s
-- | `distribute`), so what follows reads the item and has the whole record.
-- | Collections inside collections nest.
atArrayOf
  :: forall @l @n p r e k b v vl w
   . Category p
   => ArrayToItem p
  => RecordToRecord p
  => IsSymbol l
  => IsSymbol n
  => Cons l k b e
  => RowToList v vl
  => Distributed n r vl w
  => ({ | r } -> Array { | e })
  -> p { | e } [ | v ]
  -> p { | r } [ | w ]
atArrayOf f w = rmap (\o -> distribute @n o.fed o.focus) $ recordToRecord
  (toField @"focus" (lcmap f (atArray @l w)))
  (toField @"fed" identity)

-- | `atArrayOf` over an array the fed record holds: keyed by field `l`
-- | of each item, the array field `t` of the fed record and the field
-- | `n` an item's payload leaves under, all named by label
-- | (`w # atArrayField @"key" @"cells" @"cell"`). An array derived from
-- | the record is a function's, `atArrayOf`.
atArrayField
  :: forall @l @t @n p r e k b b1 v vl w
   . Category p
   => ArrayToItem p
  => RecordToRecord p
  => IsSymbol l
  => IsSymbol t
  => IsSymbol n
  => Cons l k b e
  => Cons t (Array { | e }) b1 r
  => RowToList v vl
  => Distributed n r vl w
  => p { | e } [ | v ]
  -> p { | r } [ | w ]
atArrayField = atArrayOf @l @n (Record.get (Proxy @t))

-- | `atArrayField` over an array of **rows nested in their own kind**: a
-- | row that holds rows like itself is a type that contains itself,
-- | which is written as a newtype over the row, so field `t` holds an
-- | array of that newtype `nt` and the item is typed at the row under it
-- | (`newtype Subfolder = Subfolder Folder`, `type Folder = { id :: Int,
-- | inside :: Array Subfolder, … }`, `w # atArrayNested @"id" @"inside"
-- | @"subfolder"`, `w` fed a `Folder`). An item's case carries the row
-- | under the newtype, unwrapped, beside the record fed.
-- |
-- | It is how a structure nested in itself is written. The component
-- | being defined is the item, named under `defer` (`Control.Lazy`), so
-- | each level is one collection, built when it is fed, and the
-- | component unfolds as deep as the data. A level is closed where it
-- | stands: the cases its items emit are answered there, with the level's
-- | own row, and what leaves the level is that row. So no case crosses
-- | two levels, and none carries more than one item beside the record
-- | fed, which is what keeps its row finite. Keys tell the items of one
-- | array apart and no more.
-- |
-- | Law: **agreement** — `atArrayNested @l @t @n w ≈ atArrayField @l @t @n w`
-- | up to the newtype, the array unwrapped on the way in.
atArrayNested
  :: forall @l @t @n p r e nt k b b1 v vl w
   . Category p
  => ArrayToItem p
  => RecordToRecord p
  => IsSymbol l
  => IsSymbol t
  => IsSymbol n
  => Newtype nt { | e }
  => Cons l k b e
  => Cons t (Array nt) b1 r
  => RowToList v vl
  => Distributed n r vl w
  => p { | e } [ | v ]
  -> p { | r } [ | w ]
atArrayNested = atArrayOf @l @n (map unwrap <<< Record.get (Proxy @t))
