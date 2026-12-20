-- | `Variant → Record` (`]{`) row profunctors. As at `}[`, the shape
-- | class has no `Category` above it: a `]{` component's output is not
-- | its input, so there is no `identity` of this shape but at one label, where
-- | a variant and a record are both their payload, and no `>>>` within
-- | it. Two structures meet here:
-- |
-- |   * **The merge**, `VariantToRecord`: two operands side by side, each
-- |     owning its cases of the input and emitting the one shared row —
-- |     the copairing `[f, g] : A + B -> R` at a record `R`.
-- |     `VariantToRecord.do` (`bind`/`discard`) is the merge.
-- |   * **The strength**, `Retaining` (`Data.Profunctor.Retaining`, `PUI`
-- |     instances only): `p a b -> p (Either a c) (Tuple b c)`, a Mealy
-- |     machine receiving one case at a time and keeping the carried
-- |     `c`. It is **not** the merge beside `identity`: its pair needs
-- |     the carried `c` kept, and the merge remembers nothing, so an
-- |     instance gives it a body of its own.
-- |
-- | The `]{` operands at a loop's end share their output — each emits
-- | the whole row the loop is fed next — and they form one merge.
-- | Its unit, `variantToRecordUnit`, is a method of the class, which has
-- | no `Category` above it; where `p` is one it is `identity` entered from
-- | the empty variant, never fed, at any row. Its residual operand,
-- | `variantToRecordResidual`, is `identity` from the one-case row holding
-- | the whole record. The shape's one word is `dropped @l`, the `]{`
-- | operand owning case `l` and emitting `{}`, built from the instance's
-- | own `identity`; emitting a case's payload is `PUI`'s
-- | (`concluding @l`), an optic over a component of this shape. The
-- | class, the merge and `dropped` are stated in `Data.Profunctor.Row`;
-- | this module is the shape's reading and its `do` form,
-- | `VariantToRecord.do`, which an application writes `EachOf.do`: one
-- | operand is fed and each, in its turn, gives the whole row. The
-- | strength `Retaining` and the co-strength `Coretaining` are stated
-- | positionally and live outside; a row form of either is deliberately absent
-- | (`Data.Profunctor.Row`, *What is deliberately not here*).
-- |
-- | ## Laws at `]{`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p [ | v ] { | o }` answers its cases with a row,
-- | emitting the row its case carries, or emits nothing and so is
-- | typed at every output, like the silent component; several of them are
-- | merged by `m = variantToRecord w1 w2`, inputs owned (`OwnedCasesIn`),
-- | the output **shared** — one type every operand emits, a record
-- | row: at a loop's end on `PUI`, the row the loop is fed next, which
-- | each case answered carries whole — the copairing `[f, g] : A + B ->
-- | R` of the coproduct. Each operand emits the whole row, so the
-- | merge forwards emissions as they come and keeps no gate; the `}{`
-- | merge, whose operands own fields, is the gated one.
-- |
-- |   1–2. **Repetition, Answer** — not owed. A variant input is
-- |      dispatched to one owner and `≈` counts every case fed: an
-- |      operand may emit on each or emit nothing, and whether it
-- |      emits on a case is the operand's; an operand owes the
-- |      merge nothing. What is emitted is a `{ | r }` — whole by
-- |      type, the operand's own — and where an emission needs a value
-- |      kept from earlier cases (`accumulated`) it is withheld, not
-- |      invented, until that value exists.
-- |   3. **Symmetry and associativity** — up to `≈`. A loop's `]{`
-- |      operands merge here one per case, each emitting the next row
-- |      its case carries, an operand emitting nothing among them.
-- |   4. **Projection** — `π_k` is the operand's own cases: a feed of
-- |      case `l` reaches the one operand owning `l` and no other
-- |      (`DisjointLabels`), and nothing else reaches an operand. No
-- |      trim: every operand is typed at the whole shared row
-- |      and emits it whole, so no sibling owns a field a stale runtime
-- |      copy could shadow, and the merge forwards each emission untouched
-- |      (the trim, `fieldsOwnedOut`, is for `}{`'s owned outputs alone).
-- |   5. **Preservation** — vacuous at the input: nothing is owed. What
-- |      the shape adds is that no torn row is reachable: dispatch feeds
-- |      one owner per case fed and that owner emits a whole row, so
-- |      nothing is ever assembled from two operands.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `variantToRecord w1 w2 ⊑ variantToRecord w1' w2`.
-- |
-- | On `PUI`: dispatch in, each operand's emission passed on at once —
-- | no gate, nothing held across steps (`Applicative m` suffices: the
-- | `][` instance's own body). With a loop's `]{` operands
-- | one per case, each emitting the row the loop is fed next, the shared
-- | output is the honest type and the copairing the honest mechanism.
-- | Emitting on every case fed is the operand's choice (no row needs
-- | `Eq`), not a law; a merge silent on a case fed has an operand that
-- | chose not to emit. Probes carry law and shape in test/Main.purs;
-- | 3, 4 and 6 run over every script to a bound in test/Exhaustive.purs.
-- |
-- | ## What the merge is not
-- |
-- | It is not the shape's tensor, operands owning their fields and the
-- | merge completing the row from what it remembers of the others: an
-- | operand that has not been fed has emitted nothing, and two commonly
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
