-- | `Record → Record` (× → ×) row profunctors. Three structures meet at
-- | this shape, each built on the one before:
-- |
-- |   * **`Category`** — `identity`, the wire, and `>>>`, a pipeline of
-- |     stages each passing the row it is fed. A superclass of the merge.
-- |   * **The merge**, `RecordToRecord`: two components side by side over
-- |     one shared input row, each owning its part of the output — the
-- |     pairing `⟨f, g⟩` of the product, written as a `RecordToRecord.do`
-- |     block (`bind`/`discard`).
-- |   * **The strength** (`Strong`'s `first`): a component acting on part
-- |     of a row, the rest carried past it. Here it is the merge with `identity` as
-- |     its residual operand, the wire owning every field `f` does not:
-- |     `recordToRecord f identity ≈ first f` under the diagonal `r ↦ (r,
-- |     r)`, and with nothing left to carry `≈ f`, so `identity` is the
-- |     merge's unit without the class naming one.
-- |
-- | The two words this module adds are that strength written over the
-- | merge, at row granularity `onFields` and at one label `focusField`
-- | (the field lens, `Data.Lens.Record.prop` at a carrier of the merge
-- | rather than of `Strong`, which `PUI` does not instantiate). The rest
-- | of the shape lives where it is not this shape's to coin: the
-- | co-strength `Costrong` ties the knot, which at this shape is the
-- | carrier's whole-row `looped`; the one-sided halves `atField`/`toField`
-- | and `settled` are on the floor (`Data.Profunctor.Row`), where
-- | `focusField @l ≈ toField @l <<< atField @l` at the closed singleton.
-- |
-- | ## What the shape models
-- |
-- | A `×→×` row is the **view model**: the one row the screen and the
-- | app share, the row the loop re-enters whole through `looped` and
-- | the seed's signature states. Everything typed at this shape holds,
-- | shows, edits or normalizes it — editors and selectors (`focusField
-- | @l` over a leaf), displays (fed the row, releasing the row they
-- | show), sources (each owning the field it knows) and `settled` (a
-- | correction of the row by a function of it: a bid raised to the top,
-- | a selection the filter hid dropped). Every field has the type the
-- | screen represents exactly — a text field's is `String`, a slider's a
-- | number, a selector's its option's case, a number field's the two-case
-- | `[ number, invalid ]` that keeps the text that is not one — so what
-- | the row says is what the user sees.
-- |
-- | The **data model** is never a row here. It enters and leaves on the
-- | variant edges, as the payload of an event: in through a fold
-- | (`capture @l`, `fold @l f`, `load f` at mount), out through an action
-- | (`action @l f`, `f :: row -> Aff outcomes`, where the view model is
-- | parsed into what the domain takes and a failed parse is one of the
-- | outcomes). What `×→×` itself transforms is lawful only as long as it
-- | stays total: a `dimap f g` bracket on an editor is an iso lens (a
-- | lossy `g` loses what the user typed on the next broadcast), `settled`
-- | rewrites the row whole, and `introduced @l init` grows it by a field
-- | the user then owns.
-- |
-- | What the shape cannot model is a **decision**. A stage that could say
-- | "no" to a row — a parse that fails, a validation — would withhold,
-- | and in `>>>` withholding reaches nothing: the stages after it keep
-- | the row they last held and an emitter among them replays it, so a
-- | failure shown at the field is a stale value sent from the button
-- | beside it. A decision is a sum, and a sum is a **classifier**, a
-- | function of the row returning a variant, handed to a pane (`inCase
-- | @l f` for displays and editors, `provided @l f` for emitters), which
-- | **detaches** its content on every other case — the only safe form of
-- | withholding, and why a classifier is a pane's argument and never a
-- | stage. A validating stage `p { l :: String } { l' :: Number }` was
-- | considered and rejected on these grounds (2026-11-06).
-- |
-- | ## The two laws
-- |
-- | The shape owes its carrier exactly two things, both obligations of a
-- | **record input** (Data.Profunctor.Row, "The laws", 1 and 2): a record
-- | input is shared, one feed reaching every operand of a merge, so the
-- | boundary can be owed at most one thing back. A component `w :: p { |
-- | i } { | o }` is an **editor** of the row, or at `i = o` a **display**
-- | releasing the row it was fed.
-- |
-- |   1. **Repetition** — `feed x ; feed x ≈ feed x`. Showing the same
-- |      row twice is showing it once: a feed writes the view, it never
-- |      accumulates, so a loop may re-broadcast the model freely.
-- |   2. **Answer** — a row, once: every feed is answered within its step
-- |      by at least one emission, all equal to the step's last; counting
-- |      renderings, exactly one. The row downstream is therefore always
-- |      whole and current, never torn and never stale. A **leaf** law:
-- |      leaves answer on the nose (`identity` is the echo wire,
-- |      `focusField @l` the echo with its background), a display
-- |      answers with the row it shows, and a stage built from them
-- |      without a variant keeps it — by `>>>`, by 5, by the `×→×`
-- |      words — refining the liveness half at most in time (the gather
-- |      gate). A route through a variant, `emitter >>> fold`, is `×→×`
-- |      by type and answers no feed: it releases on occurrences, owing
-- |      only that each release is a whole row. That stage is every
-- |      loop's body and is lawful as such; it is only no answering
-- |      operand, so what must show at mount stands before it, never
-- |      after.
-- |
-- | The type cannot carry either law; they are the protocol a vocabulary
-- | provider discharges at its leaves (`PUI.recordToRecordLeaf`), and
-- | the leaf-law bench checks them on the real DOM.
-- |
-- | ## The merge at `×→×`
-- |
-- | The four merge laws of Data.Profunctor.Row read here, for
-- | `m = recordToRecord w1 w2`, inputs shared (`SharedRecordInputs`, one row `i`: both
-- | operands are fed the merge's whole row), outputs owned
-- | (`OwnedRecordOutputs`) — the **pairing** `⟨f, g⟩ : C -> A × B` of the
-- | product:
-- |
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the whole row: every feed of `m`
-- |      reaches each operand whole, and nothing else does — a sibling's
-- |      emission never reaches it; cross-feed is `looped`'s, and only
-- |      there. `exact` trims:
-- |      `recordToRecord w1 w2 ≈ recordToRecord (rmap exactRow w1) w2`.
-- |   5. **Preservation** — if `w1` and `w2` obey 1 and 2, `m` does: one
-- |      release per feed, the union of both answers, so a feed changing
-- |      several fields never emits a torn row; a one-sided emission
-- |      between feeds is completed from the sibling's last
-- |      contribution. The no-torn clause holds of every operand; a
-- |      feed is released when both answered it, and one an operand sat
-- |      out releases nothing — what it learnt is kept for the next
-- |      release. Read at the wire, which always answers, the release is
-- |      the other operand's to give: the strength above.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `recordToRecord w1 w2 ⊑ recordToRecord w1' w2`.
-- |
-- | On `PUI`: broadcast in one step, gate out (written out in the
-- | instance) — the
-- | participants are the owned field labels, each retaining its last
-- | value; the merge releases once every owned field is known, withholds
-- | and drops before. An operand owning no field enrols nothing, so it is
-- | born satisfied and never starves its sibling. A merge silent after its
-- | first feed has an operand that did not answer — a leaf breaking 2, or
-- | an event-driven stage (a route through a variant) owning fields,
-- | which answers on its occurrence and which the watchdog cannot tell
-- | from a breach; one silent before any feed is unprimed (`with`,
-- | `seeded`, or a source, pointed by construction — the merge's
-- | application use, sources each owning its field and released together
-- | at registration). Probes carry law and shape in test/Main.purs; 3–6,
-- | with 5's two clauses, run over every script to a bound in
-- | test/Exhaustive.purs.
module Data.Profunctor.Row.RecordToRecord
  ( class RecordToRecord
  , recordToRecord
  , bind
  , discard
  , focusField
  , onFields
  )
  where

import Control.Category (class Category, identity)
import Data.Profunctor (class Profunctor, rmap)
import Data.Profunctor.Row (class OwnedRecordOutputs, class SharedRecordInputs, atField, toField)
import Data.Symbol (class IsSymbol)
import Data.Function (($))
import Data.Unit (Unit, unit)
import Prim.Row (class Cons)
import Record (set) as Record
import Type.Proxy (Proxy(..))

class (Profunctor p, Category p) <= RecordToRecord p where
  recordToRecord
    :: forall i1 i2 i o1 o2 o o1l o2l
     . OwnedRecordOutputs o1 o2 o o1l o2l
    => SharedRecordInputs i1 i2 i
    => p { | i1 } { | o1 }
    -> p { | i2 } { | o2 }
    -> p { | i } { | o }

bind
  :: forall p i1 i2 i o1 o2 o o1l o2l
   . RecordToRecord p
  => OwnedRecordOutputs o1 o2 o o1l o2l
  => SharedRecordInputs i1 i2 i
  => p { | i1 } { | o1 }
  -> (p { | i1 } { | o1 } -> p { | i2 } { | o2 })
  -> p { | i } { | o }
bind first cont = recordToRecord first (cont first)

discard
  :: forall p i1 i2 i o1 o2 o o1l o2l
   . RecordToRecord p
  => OwnedRecordOutputs o1 o2 o o1l o2l
  => SharedRecordInputs i1 i2 i
  => p { | i1 } { | o1 }
  -> (Unit -> p { | i2 } { | o2 })
  -> p { | i } { | o }
discard first cont = bind first (\_ -> cont unit)

-- | The strength at row granularity: the fields a **block** computes from
-- | the row put beside it, the row **plus the block's fields** leaving —
-- | the block merged with the wire. A field the row already has is a
-- | compile error. Law: a feed of `r` the block answers with `d` releases
-- | `Record.union d r`.
onFields
  :: forall p d r v dl rl
   . RecordToRecord p
  => OwnedRecordOutputs d r v dl rl
  => p { | r } { | d }
  -> p { | r } { | v }
onFields block = recordToRecord block identity

-- | The strength at one label: a component over field `l`'s value lifted
-- | to the whole row, every other field carried past it — the merge of
-- | the component, reading `l` and owning a field of its own, with the
-- | wire owning the fed row, the two re-joined by setting `l`. Its
-- | release is the merge's: a feed is answered when the component answers
-- | it, and an emission between feeds leaves with the row last fed. Law:
-- | at the closed singleton `focusField @l ≈ toField @l <<< atField @l`.
focusField
  :: forall @l p a a' b r r'
   . RecordToRecord p
  => IsSymbol l
  => Cons l a b r
  => Cons l a' b r'
  => p a a'
  -> p { | r } { | r' }
focusField w = rmap (\o -> Record.set (Proxy @l) o.focus o.rest) $ recordToRecord
  (toField @"focus" (atField @l w))
  (toField @"rest" identity)
