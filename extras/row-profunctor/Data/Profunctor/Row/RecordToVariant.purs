-- | `Record → Variant` (× → +) row profunctors. Unlike the diagonals the
-- | shape class has no `Category` above it: an emitter's output is not
-- | its input, so there is no `>>>` within the shape, and the class
-- | supplies the shape's two wires itself, read from knowledge to events
-- | — `recordToVariantUnit` at zero labels, knowledge of nothing, whose
-- | changes are no event, and `recordToVariantResidual` at one label,
-- | where a record and a variant are both their payload, passing the
-- | changes of what it is fed. Two structures meet here:
-- |
-- |   * **The merge**, `RecordToVariant`: two emitters side by side over
-- |     one shared input row, emitting into one shared output row —
-- |     shared on both sides, the record copied and the variant collapsed.
-- |     The block form is `ownedCases`, the merge with each operand's
-- |     cases owned, which `RecordToVariant.do` (`bind`/`discard`) is
-- |     written in: an emitter block lists the events that can occur.
-- |   * **The strength**, `Resolving` (`Data.Profunctor.Resolving`, `PUI`
-- |     instances only): `p a b -> p (Tuple a c) (Either b c)`, one step
-- |     of a loop answering with a decision. It is the merge of `f`
-- |     beside the **wire at a one-label row**, read at the shape: from
-- |     knowledge to events the wire passes the changes of what it is fed
-- |     (law 1), so a fed state loops and an emission of `f` is done —
-- |     the residual operand, as `identity` is the diagonals'.
-- |
-- | As a function nothing maps `{}` into `[]`, so no component of
-- | `Category` is the merge's unit; read at the shape the wire is one,
-- | `recordToVariant f recordToVariantUnit ≈ f`, and on `PUI` it is the
-- | carrier's silent component (below). The shape's one word is `joined`, the
-- | record strength at this shape: the `×→×` merge of the emitter with
-- | the wire, `recordToRecord f identity`, the fed row riding beside the
-- | emitter into its case. The class, the merge, `ownedCases` and
-- | `joined` are stated in `Data.Profunctor.Row`; this module is the
-- | shape's reading and its block form, `RecordToVariant.do`. The
-- | strength `Resolving` and the co-strength `Coresolving` mention no
-- | row and live outside; a row form of either is deliberately absent
-- | (`Data.Profunctor.Row`, *What is deliberately not here*).
-- |
-- | ## Laws at `×→+`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p { | i } [ | o ]` is an **emitter** fed a row;
-- | the merge is `recordToVariant w1 w2`, inputs shared
-- | (`SharedRecordInputs`, one row `i`: both operands fed the merge's
-- | whole row) and outputs shared (`SharedVariantOutputs`, one row every
-- | operand is typed at). An emitter block is written in the stricter
-- | `m = ownedCases w1 w2`, the merge with its **cases owned** (each
-- | operand is closed to the cases it emits, injected into the merged
-- | row, which is exactly their union, `OwnedVariantOutputs`: an emitter
-- | owns the case its label names, an action its outcomes), and the laws
-- | below are read at `m`. It is the **pairing**,
-- | read at occurrences: an emitter's output is the occurrences of its
-- | cases over time, and a record of occurrence sources is one stream
-- | of tagged occurrences, so the product of the operands' outputs is
-- | the variant of their cases. Both operands are fed and both may emit,
-- | and a case has one emitter: a block of emitters lists the events
-- | that can occur, a case written twice is a compile error naming it,
-- | and so is a handler after the block for a case nothing emits.
-- |
-- |   1. **Repetition** — owed: `feed x ; feed x ≈ feed x`. A feed writes
-- |      the replay slot; a second write of the same row changes nothing.
-- |   2. **Answer** — nothing owed: an event has no current value. A
-- |      vocabulary's emitter **arms** — fires nothing on a feed, every
-- |      emission with a cause outside the channel (a click, an `Aff`
-- |      settling, quiescence) — which is what lets a loop re-feed an
-- |      emitter without firing it; that is the leaves' protocol, not
-- |      the shape's, and the wire read at the shape answers a changed
-- |      feed. What an emission carries is the emitter's contract too:
-- |      a button replays the row last fed (`joined` of a click).
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the whole row: every feed of `m`
-- |      reaches each operand whole, arming it, and nothing else does.
-- |      `exact` is the identity: a variant carries its one tag, so an
-- |      operand's case enters the merged row as it is, unmarked, and no
-- |      two operands emit the same case.
-- |   5. **Preservation** — `m` obeys 1: a feed reaches both operands
-- |      whole, so a repeated feed is repeated to each and changes
-- |      neither; 2 owes nothing. Arming is kept too: operands answering
-- |      no feed make a passage answering none.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `ownedCases w1 w2 ⊑ ownedCases w1' w2`.
-- |
-- | On `PUI`: broadcast in, passage out — each emission exits as it
-- | occurs, nothing retained, no state (`Applicative m` suffices). Law 2
-- | is why this shape has no starvation: a silent emitter is lawful, and
-- | an absent one is the silent component (below). Probes carry law and
-- | shape in test/Main.purs (`answer ×→+` over `joined` of a click probe,
-- | the derivation every vocabulary emitter is, `PUI.replayed`; the
-- | real emitters are clicked on the leaf-law bench); 3–6, with 5's
-- | repetition and arming over `joined` emitters, run over every script
-- | to a bound in test/Exhaustive.purs.
-- |
-- | The unit — fed anything, emitting nothing, on `PUI` the silent
-- | component — is what an **absent emitter is**: a `×→+` component that exists in one
-- | state and not in another (`button @"Start" # provided @"halted"
-- | phaseOf`) is, where absent, observationally silent. That is why the
-- | type is variant-output only — silent at an inhabited *record* output
-- | would be a starved gate, which is why the record-side pane answers
-- | every feed instead (`inCase`, with the fed row). But absence is **not
-- | a copairing**: routing the input away from `w` leaves `w`'s own
-- | emission channel connected, so `lcmap f' (left w >>> right silent)`
-- | still emits when the emitter fires in the "absent" case (checked on
-- | the probe carrier). Only removing the component silences it, and
-- | removal is `Hosting`'s — the DOM's — not the algebra's. So `provided`
-- | stays a carrier primitive, and the silent component is the *value* of
-- | what it removes, not an operand it is built from.
module Data.Profunctor.Row.RecordToVariant
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedVariantOutputs, class RecordToVariant, class SharedRecordInputs, ownedCases)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o1 o2 o o1l o2l
   . RecordToVariant p
  => OwnedVariantOutputs o1 o2 o o1l o2l
  => SharedRecordInputs i1 i2 i
  => p { | i1 } [ | o1 ]
  -> (p { | i1 } [ | o1 ] -> p { | i2 } [ | o2 ])
  -> p { | i } [ | o ]
bind first cont = ownedCases first (cont first)

discard
  :: forall p i1 i2 i o1 o2 o o1l o2l
   . RecordToVariant p
  => OwnedVariantOutputs o1 o2 o o1l o2l
  => SharedRecordInputs i1 i2 i
  => p { | i1 } [ | o1 ]
  -> (Unit -> p { | i2 } [ | o2 ])
  -> p { | i } [ | o ]
discard first cont = bind first (\_ -> cont unit)
