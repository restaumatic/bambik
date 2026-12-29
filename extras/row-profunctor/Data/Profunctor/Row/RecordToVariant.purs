-- | `Record → Variant` (`}[`) row profunctors. Unlike the diagonals the
-- | shape class has no `Category` above it: a `}[` component's output is
-- | not its input, so there is no `>>>` within the shape, and the class
-- | carries its unit, `recordToVariantUnit`, fed anything and emitting
-- | nothing. `identity` crosses from record to variant only at one label,
-- | where both are their payload: the residual operand
-- | `recordToVariantResidual`, emitting each feed as the case. Two
-- | structures meet here:
-- |
-- |   * **The merge**, `RecordToVariant`: two components side by side over
-- |     one shared input row, each emitting its own cases — the record
-- |     copied, the cases owned. `RecordToVariant.do` (`bind`/`discard`)
-- |     is the merge, which lists the cases that can be emitted.
-- |   * **The strength**, `Resolving` (`Data.Profunctor.Resolving`, `PUI`
-- |     instances only): `p a b -> p (Tuple a c) (Either b c)`, one round
-- |     of a loop answering with a decision. It is the merge of `f`
-- |     beside **`identity` at a one-label row**, the residual operand, as
-- |     `identity` is the diagonals': every fed `c` loops and an
-- |     emission of `f` leaves the loop.
-- |
-- | No function maps `{}` into `[]`, so the merge's unit is no `identity` and
-- | the class carries it, `recordToVariant f recordToVariantUnit ≈ f`;
-- | on `PUI` it is the silent component (below). The shape's
-- | one word is `joined`, the record strength at this shape: the `}{`
-- | merge of the component with `identity`, `recordToRecord f identity`,
-- | the fed row riding beside the component into its case. The class,
-- | the merge and `joined` are stated in `Data.Profunctor.Row`; this
-- | module is the shape's reading and its `do` form,
-- | `RecordToVariant.do`, which an application writes `AnyOf.do`: every
-- | operand is fed and any one may answer, with its case. The strength
-- | `Resolving` and the co-strength `Coresolving` are stated
-- | positionally and live outside; a row form of either is deliberately absent
-- | (`Data.Profunctor.Row`, *What is deliberately not here*).
-- |
-- | ## Laws at `}[`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p { | i } [ | o ]` is fed a row and emits cases;
-- | the merge is `recordToVariant w1 w2`, inputs shared
-- | (one row `i`: both operands fed the merge's
-- | whole row) and **cases owned** (each operand is closed to the cases
-- | it emits, injected into the merged row, which is exactly their
-- | union, `OwnedCasesOut`: an operand owns the cases it emits), and the
-- | laws below are read at `m = recordToVariant w1 w2`. It is the
-- | **pairing**, read at emitted cases: a `}[` component's output is the
-- | cases it emits over time, and a record of operands emitting cases
-- | is one stream of tagged cases, so the product of
-- | the operands' outputs is the variant of their cases. Both operands
-- | are fed and both may emit, and a case has one operand emitting it: a
-- | merge lists the cases that can be emitted, a case written twice is
-- | a compile error naming it, and so is a `][` component after the
-- | merge answering a case nothing emits.
-- |
-- |   1–2. **Repetition, Answer** — nothing owed: a variant output has no
-- |      current value, so the shapes say nothing of what a feed, new or
-- |      repeated, provokes; `identity` emits every feed. What a `}[`
-- |      component emits on a feed is its own protocol (on `PUI`,
-- |      arming: nothing, which lets a loop re-feed it without making it
-- |      emit), not the shape's. What an emission carries is the
-- |      component's contract too: one carrying the row last fed is
-- |      `joined` over an operand emitting cases.
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the whole row: every feed of `m`
-- |      reaches each operand whole, and nothing else does. No trim: a
-- |      variant carries its one tag, so an operand's case enters the
-- |      merged row as it is, unmarked, and no two operands emit the
-- |      same case.
-- |   5. **Preservation** — vacuous: laws 1–2 owe nothing here. A
-- |      component's own protocol (on `PUI`, arming) is kept: a feed
-- |      reaches both operands whole, so operands answering no feed make
-- |      a merge answering none, and a repeated feed is repeated to each
-- |      and changes neither.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `recordToVariant w1 w2 ⊑ recordToVariant w1' w2`.
-- |
-- | On `PUI`: broadcast in, each emission passed on at once — nothing
-- | retained (`Applicative m` suffices). Law 2 is why
-- | this shape has no starvation: a silent `}[` component is lawful, and
-- | an absent one is the silent component (below). Probes carry law and
-- | shape in test/Main.purs (`answer }[` over `joined` of a probe
-- | emitting cases on demand, `clickSource`); 3–6, with arming and
-- | repetition kept over `joined` components, run over every script to a
-- | bound in test/Exhaustive.purs.
-- |
-- | The unit — fed anything, emitting nothing, on `PUI` the silent
-- | component — is what an **absent `}[` component is**: one present
-- | while the function `provided` takes returns one case and not while
-- | it returns another (on `PUI`, `w # provided @l f`) is, where
-- | absent, observationally silent. That is why
-- | the type is variant-output only — silent at an inhabited *record*
-- | output would be a starved gate, which is why `PUI`'s record-side
-- | form answers every feed instead (`inCase`, with the fed row). But
-- | absence is **not a copairing**: routing the input away from `w`
-- | leaves `w`'s own emissions connected, so `lcmap f' (left w >>>
-- | right silent)` still emits when `w` emits in the "absent" case
-- | (checked in `test/Main.purs`). Only putting the component aside
-- | silences it, and that is `PUI`'s (`Scoped`), not the algebra's. So
-- | `provided` stays a `PUI` primitive, and the silent component is the
-- | *value* of what it removes, not an operand it is built from.
module Data.Profunctor.Row.RecordToVariant
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedCasesOut, class RecordToVariant, recordToVariant)
import Data.Unit (Unit, unit)

bind
  :: forall p i o1 o2 o
   . RecordToVariant p
  => OwnedCasesOut o1 o2 o
  => p { | i } [ | o1 ]
  -> (p { | i } [ | o1 ] -> p { | i } [ | o2 ])
  -> p { | i } [ | o ]
bind first cont = recordToVariant first (cont first)

discard
  :: forall p i o1 o2 o
   . RecordToVariant p
  => OwnedCasesOut o1 o2 o
  => p { | i } [ | o1 ]
  -> (Unit -> p { | i } [ | o2 ])
  -> p { | i } [ | o ]
discard first cont = bind first (\_ -> cont unit)
