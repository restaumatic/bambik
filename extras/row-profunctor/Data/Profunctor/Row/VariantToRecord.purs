-- | `Variant → Record` (+ → ×) row profunctors. As at `×→+`, the shape
-- | class has no `Category` above it: a fold's output is not its input,
-- | so there is no wire of this shape but at one label, where a variant
-- | and a record are both their payload, and no `>>>` within it. Two
-- | structures meet here:
-- |
-- |   * **The merge**, `VariantToRecord`: two operands side by side, each
-- |     owning its cases of the input and its fields of the output —
-- |     owned on both sides, the shape's tensor with nothing shared.
-- |   * **The strength**, `Retaining` (`Data.Profunctor.Retaining`, `PUI`
-- |     instances only): `p a b -> p (Either a c) (Tuple b c)`, a Mealy
-- |     step receiving one case at a time and remembering the rest. It is
-- |     the merge of `f` beside the **wire at a one-label row**, where a
-- |     variant and a record are both their payload — the residual
-- |     operand `variantToRecordResidual`, as `identity` is the
-- |     diagonals'; what it needs beyond
-- |     plain functions is memory, which the merge supplies.
-- |
-- | A loop's folds share their output — each releases the step to the
-- | whole next model — which this merge does not allow, so the fold
-- | block is `copaired`, `+→+`'s merge at a one-case variant, and
-- | `VariantToRecord.do` (`bind`/`discard`) is written in it. The
-- | merge's unit, `variantToRecordUnit`, is a method of the class, which
-- | has no `Category` above it; where `p` is one it is the wire from the
-- | empty variant into the empty record, never fed. The shape's one word is the
-- | leaf `unshown @l`, the faceless status owning case `l`, built from
-- | the carrier's own `identity`; the fold itself is `PUI`'s, an optic
-- | over its status. The class, the merge, `copaired` and `unshown` are
-- | stated in `Data.Profunctor.Row`; this module is the shape's reading
-- | and its block form, `VariantToRecord.do`. The strength `Retaining` and the
-- | co-strength `Coretaining` mention no row and live outside; a row
-- | form of either is deliberately absent (`Data.Profunctor.Row`,
-- | *What is deliberately not here*).
-- |
-- | ## Laws at `+→×`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p [ | v ] o` is a **fold** of occurrences into
-- | the record, or a **status** — a fold with a face, or one that releases
-- | nothing and so is typed at every output like the silent component;
-- | a block of them is merged by `m = copaired w1 w2`,
-- | inputs owned (`OwnedVariantInputs`), the output **shared** — one type
-- | every operand releases, a record row or, for an application's folds
-- | on `PUI`, the **step** to the next row (`model -> model`, which
-- | `PUI.stepped` lands on the row its line was fed) — the
-- | copairing `[f, g] : A + B -> R` of the coproduct. Each
-- | operand releases the whole row, so the merge forwards releases as they
-- | come and keeps no gate; the `×→×` merge, whose operands own fields, is
-- | the gated one.
-- |
-- |   1–2. **Repetition, Answer** — not owed. A variant input is
-- |      dispatched to one owner and `≈` counts every occurrence: a fold
-- |      steps on each, a status renders each, and whether an occurrence
-- |      releases is the fold's; a status owes the channel nothing. What
-- |      is released is a `{ | r }` — whole by type, the operand's own —
-- |      and where a release needs retained state (`accumulated`) it is
-- |      withheld, not invented, before that state exists.
-- |   3. **Symmetry and associativity** — up to `≈`. A loop's folds merge
-- |      here one per case, each releasing its step to the next model,
-- |      a status among them releasing its own fold's.
-- |   4. **Projection** — `π_k` is the operand's own cases: an occurrence
-- |      of case `l` reaches the one operand owning `l` and no other
-- |      (`DisjointLabels`), and nothing else reaches an operand. `exact`
-- |      is the identity: every operand is typed at the whole shared row
-- |      and releases it whole, so no sibling owns a field a stale runtime
-- |      copy could shadow, and the merge forwards each release untouched
-- |      (`exactRow` is for `×→×`'s owned outputs alone).
-- |   5. **Preservation** — vacuous at the input: nothing is owed. What
-- |      the shape adds is that no torn row is reachable: dispatch feeds
-- |      one owner per occurrence and that owner releases a whole row, so
-- |      nothing is ever assembled from two operands.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `copaired w1 w2 ⊑ copaired w1' w2`.
-- |
-- | On `PUI`: dispatch in, passage out — each operand's release exits as
-- | it occurs, nothing retained, no gate, no step (`Applicative m`
-- | suffices: it is the `+→+` instance). With a loop's folds one per
-- | case, each releasing its step to the next model, the shared output is
-- | the honest type and the copairing the honest mechanism. Releasing on every
-- | occurrence is the fold's choice (no row needs `Eq`), not a law; a
-- | merge silent on an occurrence has an operand that chose not to
-- | release — a status. Probes carry law and shape in test/Main.purs; 3, 4
-- | and 6 run over every script to a bound in test/Exhaustive.purs.
-- |
-- | ## The merge itself
-- |
-- | `variantToRecord w1 w2` is the shape's tensor, with **no shared
-- | side**: an occurrence reaches the one operand owning its case, that
-- | operand releases the fields it owns, and the merge completes the row
-- | from what it remembers of the others. On `PUI` it keeps each field's
-- | last value and releases the whole row once every field has been heard
-- | from, withholding before; an operand owning no field contributes
-- | nothing; a contribution provoked by its own release (a resume fed
-- | back from downstream) is only known, never released again; `retain
-- | f` is it beside the one-label wire (above). It is not for a
-- | loop's folds — a fold that has not fired
-- | has released nothing, and two folds commonly write one field — which
-- | is why their block is `copaired`. Probes in test/Main.purs.
module Data.Profunctor.Row.VariantToRecord
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedVariantInputs, class VariantToVariant, copaired)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o i1l i2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => p [ | i1 ] o
  -> (p [ | i1 ] o -> p [ | i2 ] o)
  -> p [ | i ] o
bind first cont = copaired first (cont first)

discard
  :: forall p i1 i2 i o i1l i2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => p [ | i1 ] o
  -> (Unit -> p [ | i2 ] o)
  -> p [ | i ] o
discard first cont = bind first (\_ -> cont unit)
