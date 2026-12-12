-- | `Record → Variant` (× → +) row profunctors. Unlike the diagonals the
-- | shape class has no `Category` above it: an emitter's output is not
-- | its input, so there is no wire of this shape and no `>>>` within it.
-- | Two structures meet here:
-- |
-- |   * **The merge**, `RecordToVariant`: two emitters side by side over
-- |     one shared input row, emitting into one shared output row —
-- |     shared on both sides, the record copied and the variant collapsed.
-- |     The block form is `ownedCases`, the merge with each operand's
-- |     cases owned, which `RecordToVariant.do` (`bind`/`discard`) is
-- |     written in: an emitter block lists the events that can occur.
-- |   * **The strength**, `Resolving` (`Data.Profunctor.Resolving`, `PUI`
-- |     instances only): `p a b -> p (Tuple a c) (Either b c)`, one step
-- |     of a loop answering with a decision. The merge has its type with a
-- |     second component in the bystander's place (the tensor law), but
-- |     the strength is not a merge: no component is a residual operand
-- |     here, and what `resolve` needs beyond plain functions is time —
-- |     it resolves at quiescence, which the carrier supplies.
-- |
-- | Without a wire the merge has no unit a component can be — nothing
-- | maps `{}` into `[]` — so its unit is the carrier's silent component
-- | (below), named by no class. The one word this module adds is
-- | `joined`, the record strength at this shape: the `×→×` merge of the
-- | emitter with the wire, as `RecordToRecord.onFields` is, the fed row
-- | riding beside the emitter into its case — so it asks for
-- | `RecordToRecord`, the one class this module takes from another shape. The co-strength `Coresolving` and
-- | the optics `Data.Lens.Shutter`/`Coshutter` mention no row and live
-- | outside; a row form of either is deliberately absent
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
-- |   2. **Answer** — nothing: a feed is answered by no emission. It
-- |      **arms** — every emission has a cause outside the channel (a
-- |      click, an `Aff` settling, quiescence) — which is what lets
-- |      a loop re-feed an emitter without firing it. What an
-- |      emission carries is the emitter's contract, not the shape's:
-- |      a button replays the row last fed (`joined` of a click).
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the whole row: every feed of `m`
-- |      reaches each operand whole, arming it, and nothing else does.
-- |      `exact` is the identity: a variant carries its one tag, so an
-- |      operand's case enters the merged row as it is, unmarked, and no
-- |      two operands emit the same case.
-- |   5. **Preservation** — `m` obeys 1 and 2: a feed reaches both
-- |      operands whole and writes each one's replay slot, so a repeated
-- |      feed changes neither; neither answers it, so neither does their
-- |      passage.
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
-- | The carrier's silent component — fed nothing, emitting nothing — is
-- | what an **absent emitter is**: a `×→+` component that exists in one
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
  ( class RecordToVariant
  , recordToVariant
  , ownedCases
  , joined
  , bind
  , discard
  )
  where

import Control.Category (identity)
import Data.Profunctor (class Profunctor, rmap)
import Data.Profunctor.Row (class JoinedCases, class OwnedVariantOutputs, class SharedRecordInputs, class SharedVariantOutputs, toField)
import Data.Profunctor.Row.RecordToRecord (class RecordToRecord, recordToRecord)
import Data.Function (($))
import Data.Unit (Unit, unit)
import Data.Variant.Internal (VariantRep(..))
import Unsafe.Coerce (unsafeCoerce)

class Profunctor p <= RecordToVariant p where
  recordToVariant
    :: forall i1 i2 i o1 o2 o
     . SharedRecordInputs i1 i2 i
    => SharedVariantOutputs o1 o2 o
    => p { | i1 } [ | o1 ]
    -> p { | i2 } [ | o2 ]
    -> p { | i } [ | o ]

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

-- | The merge with its **cases owned**: each operand closed to the cases
-- | it emits, injected into the union — the form an emitter block is
-- | written in, for what ownership checks.
ownedCases
  :: forall p i1 i2 i o1 o2 o o1l o2l
   . RecordToVariant p
  => OwnedVariantOutputs o1 o2 o o1l o2l
  => SharedRecordInputs i1 i2 i
  => p { | i1 } [ | o1 ]
  -> p { | i2 } [ | o2 ]
  -> p { | i } [ | o ]
ownedCases a b = recordToVariant (rmap widened a) (rmap widened b)
  where
  widened :: forall v1. [ | v1 ] -> [ | o ]
  widened = unsafeCoerce

-- | **Case `l` joined with the row its emitter was fed** (`×→+`): the
-- | lens whose getter is `identity` — the record merge with the wire,
-- | the fed row riding beside the source as a field — and whose setter
-- | distributes that row into the occurrence's case, so it leaves beside
-- | the payload as one record, `{ event,
-- | model }`, under the same case. It is how an event carries the row
-- | of the **element it happened in**: an emitter inside a list element,
-- | joined there, leaves with that element's row — `( listOfAt' @"Line
-- | plated" @"dish" @"lines" … ) # joined @"Line plated"` under `#
-- | gatheredOf @"number" ticketsPage` (diner), the plated dish with its
-- | order. At an application's top level nothing is joined: the model
-- | meets the event at its fold (`PUI`'s `foldInto`, `kept`). The label
-- | **closes the source** to case `l`, and the joined case leaves closed
-- | to it too, so the source stands in an emitter block as the one
-- | emitter of `l`; a source of several
-- | outcomes names them all, `joined @(l1 + l2)`. A click is the
-- | degenerate case where the occurrence carries nothing of its own:
-- | `PUI.replayed` is this with the `{}` event dropped and the case
-- | renamed — a derivation, so no word of its own (`Data.Profunctor.Row`,
-- | *retention*).
joined
  :: forall @ls p r v v1
   . JoinedCases ls r v v1
  => RecordToRecord p
  => p { | r } [ | v ]
  -> p { | r } [ | v1 ]
joined = joinedEvery

joinedEvery :: forall p r v v1. RecordToRecord p => p { | r } [ | v ] -> p { | r } [ | v1 ]
joinedEvery source = rmap (\o -> withModel o.model o.event) $ recordToRecord
  (toField @"event" source)
  (toField @"model" identity)
  where
  withModel :: { | r } -> [ | v ] -> [ | v1 ]
  withModel r e = case (unsafeCoerce e :: VariantRep _) of
    VariantRep rep -> unsafeCoerce (VariantRep { type: rep.type, value: { event: rep.value, model: r } })
