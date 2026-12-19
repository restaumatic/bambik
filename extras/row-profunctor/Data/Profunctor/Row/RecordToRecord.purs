-- | `Record → Record` (`}{`) row profunctors. Three structures meet at
-- | this shape, each built on the one before:
-- |
-- |   * **`Category`** — `identity`, each feed emitted unchanged, and
-- |     `>>>`, a sequence of components each passing on the row it is
-- |     fed. A superclass of the merge.
-- |   * **The merge**, `RecordToRecord`: two components side by side over
-- |     one shared input row, each owning its part of the output — the
-- |     pairing `⟨f, g⟩` of the product, written as a `RecordToRecord.do`
-- |     block (`bind`/`discard`).
-- |   * **The strength** (`Strong`'s `first`): a component acting on part
-- |     of a row, the rest carried past it. Here it is the merge with `identity` as
-- |     its residual operand, `identity` owning every field `f` does not:
-- |     `recordToRecord f identity ≈ first f` under the diagonal `r ↦ (r,
-- |     r)`, and with nothing left to carry `≈ f`, so `identity` is the
-- |     merge's unit, named at the empty output `recordToRecordUnit`
-- |     (and at one field, `recordToRecordResidual`).
-- |
-- | The strength at row granularity needs no word of its own: it is the
-- | merge written with `identity`, `recordToRecord block identity`, the
-- | fields the block computes from the row put beside it (a feed of `r`
-- | the block answers with `d` releases `Record.union d r`; a field the
-- | row already has is a compile error); the carrier's `introduced`,
-- | `supplied` and `derived` are this form. The strength at one label is
-- | `focusField`, the field lens at a carrier of the merge rather than of
-- | `Strong`, which `PUI` does not instantiate: a component of one
-- | field's value lifted to the whole row, and at the closed singleton
-- | `focusField @l ≈ toField @l <<< atField @l`. The class, the merge and
-- | the words are stated in `Data.Profunctor.Row`; this module is the
-- | shape's reading and its block form, `RecordToRecord.do`, which an
-- | application writes `AllOf.do`: every operand is fed and all give
-- | their fields together. The co-strength `Costrong` closes a loop,
-- | which at this shape is the carrier's whole-row `looped`.
-- |
-- | ## What the shape carries
-- |
-- | A `}{` row holds every field at once, and the row a loop re-feeds is
-- | one: on `PUI`, the row `looped` re-enters whole and the seed's
-- | signature states. Every component typed at this shape is fed that row
-- | and releases a row — `identity`, `focusField @l` over a component of one
-- | field, a component releasing the row it was fed, and a source owning
-- | the field it supplies. A correction of the row by a function of it
-- | (a value clamped to a bound, a selection dropped once a filter
-- | excludes it) is no component of this shape: the change that calls
-- | for it leaves as an occurrence and a `][` component answers it (on
-- | `PUI`, `edits @l` and `action @l f`). Every field is typed at exactly the values it can
-- | hold — a field that holds either a number or an input that is no
-- | number is the two-case `[ number, invalid ]`, keeping the input — so
-- | the row is the whole of what is held, and nothing beside it.
-- |
-- | A value of a domain type is never a row here. It enters and leaves on
-- | the variant edges, as the payload of an occurrence: in through a `]{`
-- | component (on `PUI`, `capture @l`, at registration through the action
-- | `feeds @l` runs), out through a `][` component (on `PUI`, `action @l
-- | f`, `f :: row -> Aff cases`, where the row is parsed into what the
-- | domain takes and a failed parse is one of the cases). What `}{`
-- | itself transforms is lawful only as long as it stays total: a `dimap
-- | f g` around a component is an iso lens (a lossy `g` loses what the
-- | component emitted on the next re-feed of the row) and the carrier's
-- | `introduced @l init` grows the row by a field the wrapped component
-- | then owns.
-- |
-- | What the shape cannot express is a **decision**. A component that
-- | could say "no" to a row — a parse that fails, a validation — would
-- | withhold, and in `>>>` withholding reaches nothing: the components
-- | after it keep the row they last held and a `}[` component among them
-- | emits it again, so a failure reported at one field leaves beside a
-- | stale row. A decision is a sum, and a sum is a **classifier**, a
-- | function of the row returning a variant, handed to a carrier word
-- | that **detaches** a component on every other case (on `PUI`, `inCase
-- | @l f` around a `}{` component, `provided @l f` around a `}[` one) —
-- | the only safe form of withholding, and why a classifier is such a
-- | word's argument and never a component in sequence. A validating
-- | component `p { l :: String } { l' :: Number }` was considered and
-- | rejected on these grounds (2026-11-06).
-- |
-- | ## The two laws
-- |
-- | The shape owes its carrier exactly two things, both obligations of a
-- | **record input** (Data.Profunctor.Row, "The laws", 1 and 2): a record
-- | input is shared, one feed reaching every operand of a merge, so the
-- | boundary can be owed at most one thing back. A component `w :: p { |
-- | i } { | o }` refines the row, or at `i = o` passes it, releasing the
-- | row it was fed.
-- |
-- |   1. **Repetition** — `feed x ; feed x ≈ feed x`. Feeding the same
-- |      row twice is feeding it once: a feed sets what the component
-- |      holds, it never accumulates, so a loop may re-feed the row freely.
-- |   2. **Answer** — a row, once: every feed is answered within its step
-- |      by at least one emission, all equal to the step's last; counted
-- |      up to repetition, exactly one. The row downstream is therefore
-- |      always whole and current, never torn and never stale. A law of
-- |      the carrier's primitive components: they answer on the nose
-- |      (`identity` is the echo, `focusField @l` the echo with its
-- |      background), a component passing the row answers with the row it
-- |      was fed, and a component built from them without a variant keeps
-- |      it — by `>>>`, by 5, by the `}{` words — refining the liveness
-- |      half at most in time (the gather gate). A route through a
-- |      variant, a path of occurrences, is `}{` by type and answers no
-- |      feed: it releases on occurrences, owing only that each release is
-- |      a whole row. That component is every loop's body and is lawful as
-- |      such; it is only no answering operand, so what must release at
-- |      registration stands before it, never after.
-- |
-- | The type cannot carry either law; they are the protocol a carrier's
-- | primitive components discharge (on `PUI`, `PUI.recordToRecordLeaf`),
-- | and the leaf-law bench checks them under every vocabulary.
-- |
-- | ## The merge at `}{`
-- |
-- | The four merge laws of Data.Profunctor.Row read here, for
-- | `m = recordToRecord w1 w2`, inputs shared (one row `i`: both
-- | operands are fed the merge's whole row), outputs owned
-- | (`OwnedFieldsOut`) — the **pairing** `⟨f, g⟩ : C -> A × B` of the
-- | product:
-- |
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the whole row: every feed of `m`
-- |      reaches each operand whole, and nothing else does — a sibling's
-- |      emission never reaches it; cross-feed is `looped`'s, and only
-- |      there. `exact` trims: an operand's emission counts at the
-- |      labels it owns and at no other, whatever its runtime object
-- |      carries beyond them.
-- |   5. **Preservation** — if `w1` and `w2` obey 1 and 2, `m` does: one
-- |      release per feed, the union of both answers, so a feed changing
-- |      several fields never emits a torn row; a one-sided emission
-- |      between feeds is completed from the sibling's last
-- |      contribution. The no-torn clause holds of every operand; a
-- |      feed is released when both answered it, and one an operand sat
-- |      out releases nothing — what it learnt is kept for the next
-- |      release. Read at `identity`, which always answers, the release is
-- |      the other operand's to give: the strength above.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `recordToRecord w1 w2 ⊑ recordToRecord w1' w2`.
-- |
-- | On `PUI`: broadcast in one step, gate out (written out in the
-- | instance) — the participants are the owned field labels, each
-- | retaining its last value; the merge releases once every owned field
-- | has a value, withholds and drops before. An operand owning no field
-- | enrols nothing, so it is born satisfied and never starves its
-- | sibling. A merge silent after its first feed has an operand that did
-- | not answer — a primitive component breaking 2, or an operand
-- | releasing on occurrences (a route through a variant) owning fields,
-- | which answers on its occurrence and which the watchdog cannot tell
-- | from a breach; one silent before any feed is unprimed (`with`,
-- | `seeded`, or a source, pointed by construction — the merge's common
-- | use, sources each owning its field and released together at
-- | registration). Probes carry law and shape in test/Main.purs; 3–6,
-- | with 5's two clauses, run over every script to a bound in
-- | test/Exhaustive.purs.
module Data.Profunctor.Row.RecordToRecord
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedFieldsOut, class RecordToRecord, recordToRecord)
import Data.Unit (Unit, unit)

bind
  :: forall p i o1 o2 o
   . RecordToRecord p
  => OwnedFieldsOut o1 o2 o
  => p { | i } { | o1 }
  -> (p { | i } { | o1 } -> p { | i } { | o2 })
  -> p { | i } { | o }
bind first cont = recordToRecord first (cont first)

discard
  :: forall p i o1 o2 o
   . RecordToRecord p
  => OwnedFieldsOut o1 o2 o
  => p { | i } { | o1 }
  -> (Unit -> p { | i } { | o2 })
  -> p { | i } { | o }
discard first cont = bind first (\_ -> cont unit)
