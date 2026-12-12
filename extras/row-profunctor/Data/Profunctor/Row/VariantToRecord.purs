-- | `Variant → Record` (+ → ×) row profunctors. As at `×→+`, the shape
-- | class has no `Category` above it: a fold's output is not its input,
-- | so there is no wire of this shape and no `>>>` within it. Two
-- | structures meet here:
-- |
-- |   * **The merge**, `VariantToRecord`: two operands side by side, each
-- |     owning its cases of the input and its fields of the output —
-- |     owned on both sides, the shape's tensor with nothing shared.
-- |   * **The strength**, `Retaining` (`Data.Profunctor.Retaining`, `PUI`
-- |     instances only): `p a b -> p (Either a c) (Tuple b c)`, a Mealy
-- |     step receiving one case at a time and remembering the rest. It is
-- |     the merge of `f` and a **bystander**, an operand known to the
-- |     merge and never heard from — the nearest this shape has to a
-- |     residual operand, since no component can be one; what it needs
-- |     beyond plain functions is memory, which the merge supplies.
-- |
-- | A loop's folds share their output — each releases the step to the
-- | whole next model — which this merge does not allow, so the fold
-- | block is `copaired`, `+→+`'s merge at a one-case variant, and
-- | `VariantToRecord.do` (`bind`/`discard`) is written in it. Its unit is
-- | the wire entered from the empty variant. The one word this module
-- | adds is the leaf `unshown @l`, the faceless status owning case `l`,
-- | built from the carrier's own `identity`; the fold itself is `PUI`'s,
-- | an optic over its status. The co-strength `Coretaining` and the
-- | optics `Data.Lens.Reel`/`Coreel` mention no row and live outside; a
-- | row form of either is deliberately absent (`Data.Profunctor.Row`,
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
-- | nothing; `retain f` is it with a bystander (above). It is not for a
-- | loop's folds — a fold that has not fired
-- | has released nothing, and two folds commonly write one field — which
-- | is why their block is `copaired`. Probes in test/Main.purs.
module Data.Profunctor.Row.VariantToRecord
  ( class VariantToRecord
  , variantToRecord
  , copaired
  , bind
  , discard
  , unshown
  )
  where

import Control.Category (class Category, identity)
import Data.Profunctor (class Profunctor, lcmap, rmap)
import Data.Profunctor.Row (class OwnedRecordOutputs, class OwnedVariantInputs)
import Data.Variant (case_, inj, on)
import Type.Proxy (Proxy(..))
import Data.Profunctor.Row.VariantToVariant (class VariantToVariant, variantToVariant)
import Data.Function (const)
import Data.Unit (Unit, unit)
import Prim.Row (class Cons)

class Profunctor p <= VariantToRecord p where
  variantToRecord
    :: forall i1 i2 i o1 o2 o i1l i2l o1l o2l
     . OwnedVariantInputs i1 i2 i i1l i2l
    => OwnedRecordOutputs o1 o2 o o1l o2l
    => p [ | i1 ] { | o1 }
    -> p [ | i2 ] { | o2 }
    -> p [ | i ] { | o }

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

-- | The fold block's merge: `+→+`'s copairing at a **one-case variant**.
-- | Each operand's release is wrapped as the case `released`, the
-- | operands are merged over that shared one-case row, and the case is
-- | unwrapped — a one-case variant is its payload, so both maps are free.
copaired
  :: forall p i1 i2 i o i1l i2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => p [ | i1 ] o
  -> p [ | i2 ] o
  -> p [ | i ] o
copaired a b = rmap unwrapped (variantToVariant (rmap wrapped a) (rmap wrapped b))
  where
  wrapped :: o -> [ released :: o ]
  wrapped = inj (Proxy @"released")

  unwrapped :: [ released :: o ] -> o
  unwrapped = on (Proxy @"released") identity case_


-- | Case `l`, **unshown**: the faceless `+→×` leaf owning case `l` and
-- | showing nothing of it — `blank` with a name — wherever the case came
-- | from, an emitter or a `+→+` block. It is the status `PUI`'s `fold @l f`
-- | opens with (`fold @l f = unshown @l # folding @l f`), and it declares an
-- | outcome case of an action that is only merged, never folded, where
-- | the merge needs the case named and there is no face to name it
-- | (`unshown @l # action f`). `lcmap (const {}) identity`, like `blank`.
unshown :: forall @l p a v. Cons l a () v => Category p => Profunctor p => p [ | v ] {}
unshown = lcmap (const {}) identity
