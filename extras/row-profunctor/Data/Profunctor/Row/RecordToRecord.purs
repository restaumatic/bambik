-- | `Record → Record` (`}{`) row profunctors. Three structures meet at
-- | this shape:
-- |
-- |   * **`Category`** — `identity`, each feed emitted unchanged, and
-- |     `>>>`, a sequence of components each passing on the row it is
-- |     fed. The merge does not need it: only a word written with
-- |     `identity`, the strength among them, asks for it.
-- |   * **The merge**, `RecordToRecord`: two components side by side over
-- |     one shared input row, each owning its part of the output — the
-- |     pairing `⟨f, g⟩` of the product, written as a `RecordToRecord.do`
-- |     block (`bind`/`discard`).
-- |   * **The strength** (`Strong`'s `first`): a component acting on part
-- |     of a row, the rest carried past it. Here it is the merge with `identity` as
-- |     its residual operand, `identity` owning every field `f` does not:
-- |     `recordToRecord f identity ≈ first f` under the diagonal `r ↦ (r,
-- |     r)`. Emitting the row as the one field `fed`, `identity` is the
-- |     merge's residual operand (`toField @"fed" identity`); the
-- |     merge's unit is the zero at no field (`zeroArrow :: p { | i } {}`),
-- |     which says nothing where `identity` at `{}` would answer.
-- |
-- | The strength at row granularity needs no word of its own: it is the
-- | merge written with `identity`, `recordToRecord f identity`, the
-- | fields `f` computes from the row put beside it (a feed of `r` `f`
-- | answers with `d` emits `Record.union d r`; a field the
-- | row already has is a compile error); `PUI`'s `introduced`,
-- | `supplied` and `derived` are this form. The strength at one label is
-- | `focusField`, written at a `p` with the merge rather than with
-- | `Strong`, which `PUI` does not instantiate: a component of one
-- | field's value lifted to the whole row, and at the closed singleton
-- | `focusField @l ≈ toField @l <<< atField @l`. The class, the merge and
-- | the words are stated in `Data.Profunctor.Row`; this module is the
-- | shape's reading and its `do` form, `RecordToRecord.do`, which an
-- | application writes `AllOf.do`: every operand is fed and all give
-- | their fields together. A loop at this shape is `PUI`'s whole-row
-- | `looped`.
-- |
-- | ## What the shape carries
-- |
-- | A `}{` row holds every field at once, and the row a loop re-feeds is
-- | one: on `PUI`, the row `looped` re-enters whole and the seed's
-- | signature states. Every component typed at this shape is fed that row
-- | and emits a row — `identity`, `focusField @l` over a component of one
-- | field, a component emitting the row it was fed, and an operand
-- | owning the field it supplies. A correction of the row by a function of it
-- | (a value clamped to a bound, a selection dropped once a filter
-- | excludes it) is no component of this shape: the change that calls
-- | for it leaves as a case and a `][` component answers it (on
-- | `PUI`, `edits @l` and `action @l f`). Every field is typed at exactly the values it can
-- | hold — a field that holds either a number or an input that is no
-- | number is the two-case `[ number, invalid ]`, keeping the input — so
-- | the row is the whole of what is held, and nothing beside it.
-- |
-- | A value of a domain type is never a row here. It enters and leaves on
-- | the variant edges, as the payload of a case: in through a `]{`
-- | component (on `PUI`, `capture @l`, at registration through the action
-- | `feeds @l` runs), out through a `][` component (on `PUI`, `action @l
-- | f`, `f :: row -> Aff cases`, where the row is parsed into what the
-- | domain takes and a failed parse is one of the cases). What `}{`
-- | itself transforms is lawful only as long as it stays total: a `dimap
-- | f g` around a component is lawful as an isomorphism (a lossy `g`
-- | loses what the component emitted on the next re-feed of the row) and
-- | `PUI`'s
-- | `introduced @l init` grows the row by a field the wrapped component
-- | then owns.
-- |
-- | What the shape cannot express is a decision. A component that
-- | could say "no" to a row — a parse that fails, a validation — would
-- | withhold, and in `>>>` withholding reaches nothing: the components
-- | after it keep the row they last held and a `}[` component among them
-- | emits it again, so a failure reported at one field leaves beside a
-- | stale row. A decision is a sum: a function of the row returning a
-- | variant — the function `provided` takes — handed to an instance's
-- | word that detaches a component on every other case (on `PUI`,
-- | `inCase @l f` around a `}{` component, `provided @l f` around a `}[`
-- | one) — the only safe form of withholding, and why such a function is
-- | the word's argument and never a component in sequence. A validating
-- | component `p { l :: String } { l' :: Number }` was considered and
-- | rejected on these grounds (2026-11-06).
-- |
-- | ## The two laws
-- |
-- | The shape owes exactly two things, both obligations of a
-- | **record input** (Data.Profunctor.Row, "The laws", 1 and 2): a record
-- | input is shared, one feed reaching every operand of a merge, so a
-- | feed can be owed at most one thing back. A component `w :: p { |
-- | i } { | o }` refines the row, or at `i = o` passes it, emitting the
-- | row it was fed.
-- |
-- |   1. **Repetition** — `feed x ; feed x ≈ feed x`. Feeding the same
-- |      row twice is feeding it once: a feed sets what the component
-- |      holds, it never accumulates, so a loop may re-feed the row freely.
-- |   2. **Answer** — a row, once: every feed is answered within its step
-- |      by at least one emission, all equal to the step's last; counted
-- |      up to repetition, exactly one. The row downstream is therefore
-- |      always whole and current, never torn and never stale. A law of
-- |      an instance's primitive components: they answer on the nose
-- |      (`identity` with the row it is fed, `focusField @l` with its
-- |      component's answer and the carried `c`), a component passing
-- |      the row answers with the row it was fed, and a component built
-- |      from them without a variant keeps it — by `>>>`, by 5, by the
-- |      `}{` words — refining the liveness half at most in time (on
-- |      `PUI`, the record gate). A route through a variant, a sequence
-- |      `}[ >>> ][ >>> ]{`, is `}{` by type and answers no
-- |      feed: it emits on cases, owing only that each emission is
-- |      a whole row. That component is every loop's body and is lawful as
-- |      such; it is only no answering operand, so what must emit before
-- |      any feed stands before it, never after.
-- |
-- | The type cannot carry either law; instances discharge them; see
-- | test/Main.purs.
-- |
-- | ## The merge at `}{`
-- |
-- | The four merge laws of Data.Profunctor.Row read here, for
-- | `m = recordToRecord w1 w2`, inputs shared (one row `i`: both
-- | operands are fed the merge's whole row), outputs owned
-- | (`Owned`) — the **pairing** `⟨f, g⟩ : C -> A × B` of the
-- | product:
-- |
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the whole row: every feed of `m`
-- |      reaches each operand whole, and nothing else does — a sibling's
-- |      emission never reaches it; cross-feed is `looped`'s, and only
-- |      there. The emission is trimmed to the operand's owned labels
-- |      (`ownedLabels`): it counts at those and at no other,
-- |      whatever its runtime object carries beyond them.
-- |   5. **Preservation** — if `w1` and `w2` obey 1 and 2, `m` does: one
-- |      emission per feed, the union of both answers, so a feed changing
-- |      several fields never emits a torn row; a one-sided emission
-- |      between feeds is completed from the sibling's last
-- |      contribution. The no-torn clause holds of every operand; whether
-- |      a feed an operand sat out emits is the record gate's (on `PUI`,
-- |      `PUI`'s header). Read at `identity`, which always answers, the
-- |      emission is the other operand's to give: the strength above.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `recordToRecord w1 w2 ⊑ recordToRecord w1' w2`.
-- |
-- | On `PUI`: broadcast in one step, the record gate out over the owned
-- | field labels (`PUI`'s header). A merge silent after its first feed
-- | has an operand that did not answer — a primitive component breaking
-- | 2, or an operand emitting on cases (a route through a variant)
-- | owning fields, which answers on its case and which the watchdog
-- | cannot tell from a breach; one silent before any feed has no operand
-- | emitting before input (`with`, `seeded`, or a component announcing
-- | by construction — the merge's common use, components each owning
-- | its field and emitting together at registration). Probes carry law
-- | and shape in test/Main.purs; 3–6,
-- | with 5's two clauses, run over every script to a bound in
-- | test/Exhaustive.purs.
module Data.Profunctor.Row.RecordToRecord
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class Owned, class RecordToRecord, recordToRecord)
import Data.Unit (Unit, unit)

bind
  :: forall p i o1 o2 o
   . RecordToRecord p
  => Owned o1 o2 o
  => p { | i } { | o1 }
  -> (p { | i } { | o1 } -> p { | i } { | o2 })
  -> p { | i } { | o }
bind first cont = recordToRecord first (cont first)

discard
  :: forall p i o1 o2 o
   . RecordToRecord p
  => Owned o1 o2 o
  => p { | i } { | o1 }
  -> (Unit -> p { | i } { | o2 })
  -> p { | i } { | o }
discard first cont = bind first (\_ -> cont unit)
