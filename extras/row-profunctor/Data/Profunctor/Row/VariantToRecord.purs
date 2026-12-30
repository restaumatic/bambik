-- | `Variant → Record` (`]{`) row profunctors. As at `}[`, the shape
-- | class has no `Category` above it: a `]{` component's output is not
-- | its input, so there is no `identity` of this shape but at one label,
-- | where a variant and a record are both their payload, and no `>>>`
-- | within it. A variant input is owned and a record output is owned, so
-- | this is the one merge with both sides owned.
-- |
-- |   * **The merge**, `VariantToRecord`: two operands side by side, each
-- |     owning its cases of the input and its fields of the output. A
-- |     case reaches one operand; what it gives leaves beside what the
-- |     other gave last. `VariantToRecord.do` (`bind`/`discard`) is the
-- |     merge, which an application writes `EachOf.do`: each operand, in
-- |     its turn, gives its own fields.
-- |   * **The strength**, `p a b -> p (a + c) (b × c)`: a Mealy machine
-- |     receiving one case at a time and keeping the carried `c`. It is
-- |     the merge beside the residual operand, `toField @"rest" (atCase
-- |     @"rest" identity)`: the carried `c` is kept by the merge, as any
-- |     operand's fields are.
-- |
-- | An operand of this merge is a fold of its cases into its fields: it
-- | is fed a case and emits what its fields are next. The merge does not
-- | give it a first value: until an operand has emitted, its fields are
-- | not known and the row is withheld (the gate opens only on what its
-- | producers say), so a merge whose row is owed from the start has
-- | operands that say their first value themselves.
-- |
-- | Its unit, `variantToRecordUnit`, is `identity` owning nothing on
-- | either side, never fed and emitting no field. The shape's one word
-- | is `dropped @l`, the `]{` operand owning case `l` and emitting `{}`.
-- | Components fed their own cases and each emitting one whole type are
-- | not merged here: that is the fanin (`Data.Profunctor.Row.Fanin`),
-- | which keeps nothing.
-- |
-- | ## Laws at `]{`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape,
-- | at `m = variantToRecord w1 w2`, inputs owned (`Owned`) and
-- | outputs owned (`Owned`).
-- |
-- |   1. **Repetition** — not owed: a variant input is dispatched to one
-- |      owner and `≈` counts every case fed.
-- |   2. **Answer** — a case fed is answered with at most one row, at
-- |      the end of its step: when the operand owning the case owns a
-- |      field and emitted within the step, and every field of the row
-- |      has been heard from. An operand owning no field answers
-- |      nothing.
-- |   3. **Symmetry and associativity** — up to `≈`, with
-- |      `variantToRecord w variantToRecordUnit ≈ w`.
-- |   4. **Projection** — `π_k` is the operand's own cases: a feed of
-- |      case `l` reaches the one operand owning `l` and no other, and
-- |      an operand counts only at its own fields: its emission is
-- |      trimmed to them (`ownedLabels`), so a stale copy of a
-- |      sibling's field never shadows the sibling's own.
-- |   5. **Preservation** — no torn row: a row leaves only whole, every
-- |      field as its owner last gave it.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `variantToRecord w1 w2 ⊑ variantToRecord w1' w2`.
-- |
-- | On `PUI`: dispatch in, the record gate out — the `}{` merge's own
-- | gate, fed by one operand at a time. Probes carry the law in
-- | test/Main.purs; 3 (with the unit), 4, exactness and 6 run over every
-- | script to a bound in test/Exhaustive.purs.
module Data.Profunctor.Row.VariantToRecord
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class Owned, class VariantToRecord, variantToRecord)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o1 o2 o
   . VariantToRecord p
  => Owned i1 i2 i
  => Owned o1 o2 o
  => p [ | i1 ] { | o1 }
  -> (p [ | i1 ] { | o1 } -> p [ | i2 ] { | o2 })
  -> p [ | i ] { | o }
bind first cont = variantToRecord first (cont first)

discard
  :: forall p i1 i2 i o1 o2 o
   . VariantToRecord p
  => Owned i1 i2 i
  => Owned o1 o2 o
  => p [ | i1 ] { | o1 }
  -> (Unit -> p [ | i2 ] { | o2 })
  -> p [ | i ] { | o }
discard first cont = bind first (\_ -> cont unit)
