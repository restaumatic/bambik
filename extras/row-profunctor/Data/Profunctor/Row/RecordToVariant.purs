-- | `Record → Variant` (`}[`) row profunctors. Unlike the diagonals the
-- | shape class has no `Category` above it: a `}[` component's output is
-- | not its input, so there is no `>>>` within the shape, and the class
-- | carries its unit, `recordToVariantUnit`, fed anything and emitting
-- | nothing. `identity` crosses from record to variant only at one label,
-- | where both are their payload: the residual operand
-- | `recordToVariantResidual`, echoing each feed as the case. Two
-- | structures meet here:
-- |
-- |   * **The merge**, `RecordToVariant`: two components side by side over
-- |     one shared input row, each emitting its own cases — the record
-- |     copied, the cases owned. `RecordToVariant.do` (`bind`/`discard`)
-- |     is the merge: a block lists the occurrences that can happen.
-- |   * **The strength**, `Resolving` (`Data.Profunctor.Resolving`, `PUI`
-- |     instances only): `p a b -> p (Tuple a c) (Either b c)`, one step
-- |     of a loop answering with a decision. It is the merge of `f`
-- |     beside **`identity` at a one-label row**, the residual operand, as
-- |     `identity` is the diagonals': every fed `c` loops and an
-- |     emission of `f` leaves the loop.
-- |
-- | No function maps `{}` into `[]`, so the merge's unit is no `identity` and
-- | the class carries it, `recordToVariant f recordToVariantUnit ≈ f`;
-- | on `PUI` it is the carrier's silent component (below). The shape's
-- | one word is `joined`, the record strength at this shape: the `}{`
-- | merge of the component with `identity`, `recordToRecord f identity`,
-- | the fed row riding beside the component into its case. The class,
-- | the merge and `joined` are stated in `Data.Profunctor.Row`; this
-- | module is the shape's reading and its block form,
-- | `RecordToVariant.do`, which an application writes `AnyOf.do`: every
-- | operand is fed and any one may answer, with its case. The strength
-- | `Resolving` and the co-strength `Coresolving` mention no row and live
-- | outside; a row form of either is deliberately absent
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
-- | **pairing**, read at occurrences: a `}[` component's output is the
-- | occurrences of its cases over time, and a record of sources of
-- | occurrences is one stream of tagged occurrences, so the product of
-- | the operands' outputs is the variant of their cases. Both operands
-- | are fed and both may emit, and a case has one operand emitting it: a
-- | block lists the occurrences that can happen, a case written twice is
-- | a compile error naming it, and so is a `][` component after the
-- | block answering a case nothing emits.
-- |
-- |   1–2. **Repetition, Answer** — nothing owed: a variant output has no
-- |      current value, so the shapes say nothing of what a feed, new or
-- |      repeated, provokes; `identity` echoes every feed. A `}[` component
-- |      a carrier supplies **arms** — fires nothing on a feed, every
-- |      emission with a cause outside the channel (an input from the
-- |      host, an `Aff` settling, quiescence) — which is what lets a loop
-- |      re-feed it without firing it, and so a repeated feed changes
-- |      nothing either (a feed writes the replay slot; a second write of
-- |      the same row changes nothing); that is the component's own
-- |      protocol, not the shape's. What an emission carries is the
-- |      component's contract too: one replaying the row last fed is
-- |      `joined` over a source of occurrences.
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the whole row: every feed of `m`
-- |      reaches each operand whole, arming it, and nothing else does.
-- |      `exact` is the identity: a variant carries its one tag, so an
-- |      operand's case enters the merged row as it is, unmarked, and no
-- |      two operands emit the same case.
-- |   5. **Preservation** — vacuous for the laws; the arming protocol is
-- |      kept: a feed reaches both operands whole, so operands answering
-- |      no feed make a passage answering none, and a repeated feed is
-- |      repeated to each and changes neither.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `recordToVariant w1 w2 ⊑ recordToVariant w1' w2`.
-- |
-- | On `PUI`: broadcast in, passage out — each emission exits as it
-- | occurs, nothing retained, no state (`Applicative m` suffices). Law 2
-- | is why
-- | this shape has no starvation: a silent `}[` component is lawful, and
-- | an absent one is the silent component (below). Probes carry law and
-- | shape in test/Main.purs (`answer }[` over `joined` of a probe source
-- | firing on demand, `clickSource`: the derivation `PUI.replayed` is and
-- | every vocabulary's `}[` primitive uses; the vocabularies' own are
-- | fired on the leaf-law bench);
-- | 3–6, with arming and repetition kept over `joined` components, run
-- | over every script to a bound in test/Exhaustive.purs.
-- |
-- | The unit — fed anything, emitting nothing, on `PUI` the silent
-- | component — is what an **absent `}[` component is**: one present
-- | under one case of a classifier and not under another (on `PUI`, `w #
-- | provided @l f`) is, where absent, observationally silent. That is why
-- | the type is variant-output only — silent at an inhabited *record*
-- | output would be a starved gate, which is why the carrier's record-side
-- | form answers every feed instead (`inCase`, with the fed row). But
-- | absence is **not a copairing**: routing the input away from `w`
-- | leaves `w`'s own emission channel connected, so `lcmap f' (left w >>>
-- | right silent)` still emits when `w` fires in the "absent" case
-- | (checked on the probe carrier). Only removing the component silences
-- | it, and removal is the carrier's (`Hosting`), not the algebra's. So
-- | `provided` stays a carrier primitive, and the silent component is the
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
