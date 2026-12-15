-- | `Variant → Record` (`[>}`) row profunctors. As at `{>]`, the shape
-- | class has no `Category` above it: a conclusion's output is not its input,
-- | so there is no wire of this shape but at one label, where a variant
-- | and a record are both their payload, and no `>>>` within it. Two
-- | structures meet here:
-- |
-- |   * **The merge**, `VariantToRecord`: two operands side by side, each
-- |     owning its cases of the input and releasing the one shared row —
-- |     the copairing `[f, g] : A + B -> R` at a record `R`.
-- |     `VariantToRecord.do` (`bind`/`discard`) is the merge.
-- |   * **The strength**, `Retaining` (`Data.Profunctor.Retaining`, `PUI`
-- |     instances only): `p a b -> p (Either a c) (Tuple b c)`, a Mealy
-- |     step receiving one case at a time and remembering the rest. It is
-- |     **not** the merge beside a wire: its pair needs memory, and the
-- |     merge has none, so a carrier gives it a body of its own.
-- |
-- | A loop's conclusions share their output — each releases the whole of
-- | what is known next — and the merge is their block. Its unit,
-- | `variantToRecordUnit`, is a method of the class, which has no
-- | `Category` above it; where `p` is one it is the wire entered from the
-- | empty variant, never fed, at any row. Its residual operand,
-- | `variantToRecordResidual`, is the wire from the one-case row holding
-- | the whole record. The shape's one word is the leaf `untold @l`, the
-- | faceless status owning case `l`, built from the carrier's own
-- | `identity`; a conclusion itself is `PUI`'s, an optic over its
-- | status. The class, the merge and `untold` are stated in
-- | `Data.Profunctor.Row`; this module is the shape's reading and its
-- | block form, `VariantToRecord.do`, which an application writes
-- | `EachOf.do`: one operand is fed and each, in its turn, gives the
-- | whole row. The strength `Retaining` and the
-- | co-strength `Coretaining` mention no row and live outside; a row
-- | form of either is deliberately absent (`Data.Profunctor.Row`,
-- | *What is deliberately not here*).
-- |
-- | ## Laws at `[>}`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p [ | v ] { | o }` is a **conclusion**, releasing
-- | the row its case carries, or a **status** — a conclusion with a face,
-- | or one that releases nothing and so is typed at every output like the
-- | silent component; a block of them is merged by `m = variantToRecord
-- | w1 w2`,
-- | inputs owned (`OwnedCasesIn`), the output **shared** — one type
-- | every operand releases, a record row: for an application's
-- | conclusions on `PUI`, the next model, which each case answered
-- | carries whole — the
-- | copairing `[f, g] : A + B -> R` of the coproduct. Each
-- | operand releases the whole row, so the merge forwards releases as they
-- | come and keeps no gate; the `{>}` merge, whose operands own fields, is
-- | the gated one.
-- |
-- |   1–2. **Repetition, Answer** — not owed. A variant input is
-- |      dispatched to one owner and `≈` counts every occurrence: a
-- |      conclusion releases on each, a status renders each, and whether
-- |      an occurrence releases is the operand's; a status owes the
-- |      channel nothing. What
-- |      is released is a `{ | r }` — whole by type, the operand's own —
-- |      and where a release needs retained state (`accumulated`) it is
-- |      withheld, not invented, before that state exists.
-- |   3. **Symmetry and associativity** — up to `≈`. A loop's
-- |      conclusions merge here one per case, each releasing the next
-- |      model its case carries, a status among them releasing its own.
-- |   4. **Projection** — `π_k` is the operand's own cases: an occurrence
-- |      of case `l` reaches the one operand owning `l` and no other
-- |      (`DisjointLabels`), and nothing else reaches an operand. `exact`
-- |      is the identity: every operand is typed at the whole shared row
-- |      and releases it whole, so no sibling owns a field a stale runtime
-- |      copy could shadow, and the merge forwards each release untouched
-- |      (the trim is for `{>}`'s owned outputs alone).
-- |   5. **Preservation** — vacuous at the input: nothing is owed. What
-- |      the shape adds is that no torn row is reachable: dispatch feeds
-- |      one owner per occurrence and that owner releases a whole row, so
-- |      nothing is ever assembled from two operands.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `variantToRecord w1 w2 ⊑ variantToRecord w1' w2`.
-- |
-- | On `PUI`: dispatch in, passage out — each operand's release exits as
-- | it occurs, nothing retained, no gate, no step (`Applicative m`
-- | suffices: the `[>]` instance's own body). With a loop's conclusions one per
-- | case, each releasing the next model, the shared output is
-- | the honest type and the copairing the honest mechanism. Releasing on every
-- | occurrence is the conclusion's choice (no row needs `Eq`), not a law; a
-- | merge silent on an occurrence has an operand that chose not to
-- | release. Probes carry law and shape in test/Main.purs; 3, 4
-- | and 6 run over every script to a bound in test/Exhaustive.purs.
-- |
-- | ## What the merge is not
-- |
-- | It is not the shape's tensor, operands owning their fields and the
-- | merge completing the row from what it remembers of the others: a
-- | conclusion that has not fired has released nothing, and two commonly
-- | write one field. The memory such a merge needs is on `PUI` only in
-- | the body of `retain`.
module Data.Profunctor.Row.VariantToRecord
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedCasesIn, class VariantToRecord, variantToRecord)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o
   . VariantToRecord p
  => OwnedCasesIn i1 i2 i
  => p [ | i1 ] { | o }
  -> (p [ | i1 ] { | o } -> p [ | i2 ] { | o })
  -> p [ | i ] { | o }
bind first cont = variantToRecord first (cont first)

discard
  :: forall p i1 i2 i o
   . VariantToRecord p
  => OwnedCasesIn i1 i2 i
  => p [ | i1 ] { | o }
  -> (Unit -> p [ | i2 ] { | o })
  -> p [ | i ] { | o }
discard first cont = bind first (\_ -> cont unit)
