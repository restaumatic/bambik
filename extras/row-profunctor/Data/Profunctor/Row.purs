-- | A **row profunctor** is a profunctor `p a b` where type parameters `a`
-- | and `b` are **row types** under a carrier:
-- |
-- |   * **`Record`** — the product `×`: every row label present at once.
-- |   * **`Variant`** — the sum `+`: exactly one row label at a time.
-- |
-- | So `p (Record a) (Variant b)` (in short `p {|a} [|b]`) instantiates
-- | profunctor parameters as Record of row `a` and Variant of row `b`.
-- |
-- | Choosing a carrier for each parameter gives the four **row profunctor
-- | shapes**, one module each. Each shape indexes a unary
-- | **strength**/**co-strength** and a binary **merge** typeclass. Each
-- | strength and co-strength alike generates an **optic**.
-- |
-- | ```
-- | shape        strength     strength optic  co-strength    co-strength optic  merge
-- | -----------  -----------  --------------  -------------  -----------------  -----------------
-- | p {|a} {|b}  Strong       Lens            Costrong **    Colens *           RecordToRecord *
-- | p [|a] [|b]  Choice       Prism           Cochoice       Coprism *          VariantToVariant *
-- | p {|a} [|b]  Resolving *  Shutter *       Coresolving *  Coshutter *        RecordToVariant *
-- | p [|a] {|b}  Retaining *  Reel *          Coretaining *  Coreel *           VariantToRecord *
-- | ```
-- |
-- | `*` marks what this library introduces; the rest is the ecosystem's
-- | (`Strong`/`Choice` with their `Lens`/`Prism`, and the duals
-- | `Costrong`/`Cochoice`, whose optics `Colens`/`Coprism` the ecosystem
-- | never built). `**`: the raw `unfirst` composite is dead on a gated
-- | carrier, so the knot at this shape needs a starting point — the
-- | whole-row `looped` (`PUI`'s, primed by its first feed) — while the `+`
-- | side needs no class of its own, `unleft` holding raw. For the
-- | ecosystem pairs the optics follow by Pastro–Street (`Strong`/`Choice`
-- | are lawful Tambara modules, so `Lens`/`Prism` — and, dually,
-- | `Colens`/`Coprism` — are representation theorems). The four **coined**
-- | optics are profunctor-encoded classes with **sound existential
-- | constructors and no completeness claim**: the mixed strengths carry no
-- | unit or composition coherence (`Data.Profunctor.Resolving`), so
-- | Pastro–Street does not apply — and indeed `identity` inhabits
-- | `Shutter a b a b` while no existential shutter produces it (every
-- | existential carries an escape `s → t`). On the **mixed** shapes the
-- | background *crosses* carriers (`resolve :: p a b -> p (Tuple a c) (Either
-- | b c)`), which is not a Tambara action — hence the coinage, and hence
-- | `PUI m` instances but no `(->)`: `resolve` needs quiescence (time),
-- | `retain` needs memory (state).
-- |
-- | Neither the classes nor the optics mention a row, so neither lives in
-- | `Data.Profunctor.Row.*`: they follow the ecosystem's layout, one class
-- | per module beside `Strong`/`Costrong` and one optic per module beside
-- | `Data.Lens.Lens`/`.Prism`, under the `extras/profunctor` and
-- | `extras/lenses` source roots — complements of the ecosystem's families,
-- | mentioning no `PUI`, no row and no carrier. The row layer is a third
-- | root, `extras/row-profunctor`: bambik's own invention, still
-- | carrier-agnostic, with `PUI` one carrier that satisfies it; `src/` is
-- | the UI library, `extras/` the algebra it stands on. The whole-row knot
-- | `looped` and the point it is closed with (`with`, over `announce`) are
-- | the carrier's, in `PUI`: a beginning and feedback are the two things a
-- | timeless carrier lacks, so they are stated where the carrier is, not as
-- | classes.
-- |
-- | What makes such a profunctor a row profunctor is the structure its
-- | shape supports: for each shape, a **merge** combining two profunctors
-- | over labelled rows into one over the combined row, symmetric and
-- | associative (*The laws*) — every shape a commutative semigroup on
-- | labelled rows, written with qualified-do (`RecordToRecord.do`), the
-- | labels of the merged output exactly the labels the operands own.
-- |
-- | Around each merge sit the functions that place a profunctor **into** a
-- | row. A function lives where the sides it constrains do: one
-- | constraining both sides in its shape's module, one constraining a
-- | single side here on the floor, so that no shape module imports
-- | another. The four shape modules' functions, by role:
-- |
-- | ```
-- | shape        focus       unit     retention
-- | -----------  ----------  -------  -----------------
-- | p {|a} {|b}  focusField
-- | p [|a] [|b]  focusCase
-- | p {|a} [|b]                       joined
-- | p [|a] {|b}              unshown
-- | ```
-- |
-- | This is **every function the four shape modules export** beside their
-- | merge, its `do` sugar and the diagonal introducers `onField`/`onFields`/`onCase`/`onCases`,
-- | and each empty cell is a fact:
-- |
-- |   * **focus** — the pure shapes' strength optic at one label (`Lens`,
-- |     `Prism`): `focusField`, the leaf lift making every label-indexed
-- |     editor a whole-row citizen, and `focusCase`, the dialog's. The
-- |     mixed strengths' optics (`Shutter`, `Reel`) and every co-strength
-- |     optic have **no row form** (below).
-- |   * **unit** — one shape only: no merge class carries a unit, and the
-- |     algebra names no unit but `Category`'s `identity`. Three shapes
-- |     reach theirs from it — `identity` at `+→+`, the `{}` wire at the
-- |     merge's row (`lcmap (const {}) identity`) at `×→×`, `lcmap case_
-- |     identity` at `+→×`, where `unshown @l` is that unit named at one
-- |     case: the faceless leaf owning case `l`, the status a silent fold
-- |     opens with (the fold itself is `PUI`'s, `fold @l f = unshown @l #
-- |     folding @l f`). `×→+`'s cannot be a wire, since no wire fabricates
-- |     a case (`{}` is terminal, `Variant ()` initial): over the algebra
-- |     that merge is a semigroup, and a carrier with *nothing* in it
-- |     supplies the unit as its own structure — `PUI`'s silent component —
-- |     named by no class. None of these is a law: the merge laws are
-- |     symmetry and associativity (*The laws*).
-- |   * **retention** — one shape only: `×→×`'s `Strong` at `×→+`, `first`
-- |     around an occurrence source, its state channel carrying the fed
-- |     row out with each occurrence (`joined`, `{ event, model }`), the
-- |     case the source's own and never renamed. A click, whose occurrence
-- |     carries nothing, is `joined` with the `{}` event dropped and the
-- |     case renamed (`PUI.replayed` writes that derivation itself). `+→×`
-- |     has no `Choice` mirror, because `left` would release an `Either`,
-- |     never a record — an event riding beside a record output needs
-- |     `Retaining`'s memory.
-- |   * **no rename column** — a `dimap`-only word relabelling a closed
-- |     singleton on both sides has no reach: its one use is re-labelling
-- |     a component built at a fixed label, which guardrails L3 forbids,
-- |     and a two-sided record↔variant conversion is a classifier, a
-- |     business function.
-- |
-- | What is deliberately *not* here: the one-sided words
-- | (`atField`/`toField`, `atCase`/`toCase`, `settled`), which are the
-- | floor's (*The shared floor*); the seed `with` (no variant-input shape
-- | could mirror it, there being no point at a variant input) and the knot
-- | `looped`, both `PUI`'s; and, on grounds of the row discipline rather
-- | than reach, **every row form of a mixed strength or a co-strength**. A
-- | sub-row focus (a sub-record focused with the rest escaping as a case,
-- | or a sub-variant with the other cases retained as a field) **narrows**
-- | a stage's input and **widens** its output, and a stage is typed at one
-- | row, the row its business function is typed at (guardrails L18): a
-- | sub-record a stage should see is the model's own nesting under `group
-- | @l`, a sub-variant a case a pane adopts. The library names no coercion
-- | at all — the one reshape it needs is bare `lcmap (const {})` where a
-- | vocabulary places `{}`-input chrome. A per-shape knot (a hidden seeded
-- | field, a re-entering case, a fold's accumulator, an unfold's resume
-- | case) is **subsumed** by a model field under `looped` (guardrails L14).
-- | Each of these had a word once and went on exactly those grounds
-- | (2026-10-14); the optics they encoded stay stated in extras/lenses at
-- | arbitrary `s t a b`, as business optics (test/BusinessOptics.purs).
-- | A reshape *drops* the complement — chrome placed with `lcmap (const
-- | {})` reads none of the row — while a focus *threads* it
-- | (`Strong`/`Choice`); neither reshape is a word of the floor.
-- |
-- | The pure shapes' two-sided words and the floor's one-sided halves form
-- | one **single-label grid**, the same three words over records and
-- | variants. A closed singleton is its payload (`{ l :: a } ≅ a ≅ [ l ::
-- | a ]`), and the three are the three ways to use that:
-- |
-- | ```
-- |                 both sides,     input side   output side
-- |                 rest threaded
-- | --------------  --------------  -----------  -----------
-- | records  ×→×    focusField      atField      toField
-- | variants +→+    focusCase       atCase       toCase
-- | ```
-- |
-- | The halves are open where the tensor gives a map for free and closed
-- | where it does not: a field is **read from** any record holding it and
-- | a case **injected into** any variant holding it (`atField`, `toCase`:
-- | the projection and the injection, `Cons l a b r`), while a record is
-- | **built** and a variant **eliminated** only at the singleton
-- | (`toField`, `atCase`: `Cons l a () r`). At the closed singleton the
-- | focus is its two halves, `focusField @l = toField @l <<< atField @l`
-- | and likewise over cases; the halves are not derivable from the focus
-- | (a two-sided wrap does not split), so the two `Profunctor` words per
-- | shape are generators. None takes a function: business functions are
-- | arguments of leaves, never adopters (guardrails L3). The grid is
-- | symmetric in form and asymmetric in reach: a label-indexed leaf
-- | already emits its labelled row and reads its input through its own
-- | read function, so applications meet no bare record side to adopt and
-- | `atField` is law-tested only, while the carrier's own words stand on
-- | the other three halves: a bare value leaves as a field or a case
-- | (`toField` under `PUI.derivation`, `toCase` naming the step of
-- | `stepped` and the edit of `editsOf`) and a case's bare payload is
-- | handed to a component (`atCase` placing a status face at its case
-- | and an action at the case that starts it). The entry outside the
-- | grid is `splitVariant`, a plain
-- | function rather than a placement: the dispatch the `+→+` merge splits
-- | with.
-- |
-- | The merges are the **universal properties of the two tensors**, read
-- | at labelled rows, and that is where each one's sharing comes from:
-- |
-- | ```
-- | shape  merge                       input    output
-- | -----  --------------------------  -------  ------
-- | ×→×    pairing    ⟨f, g⟩ : C → A×B  shared   owned
-- | ×→+    pairing    ⟨f, g⟩ : C → A×B  shared   owned
-- | +→+    copairing  [f, g] : A+B → C  owned    shared
-- | +→×    copairing  [f, g] : A+B → C  owned    shared
-- | ```
-- |
-- | The **pairing** is the product's: a record can be copied, so every
-- | operand is fed the whole row, and a field has no way to merge two
-- | values, so each has exactly one producer. The **copairing** is the
-- | coproduct's: a case cannot be copied, so each has exactly one handler,
-- | and the target is whatever the handlers agree on, so the output is one
-- | row every operand is typed at — at `+→+` any operand may emit any
-- | case, at `+→×` each operand releases the whole row. `×→+` is the
-- | pairing read at **occurrences**: an emitter's output is not a value
-- | of its variant but the occurrences of its cases over time, and a
-- | record of occurrence sources is one stream of tagged occurrences
-- | (tag each going one way, filter by tag coming back), so the product
-- | of the operands' outputs is the variant of their cases, each case
-- | with exactly one emitter. So a `×` input is shared and a `+` input
-- | owned, always, and the **input decides** the output: every merge has
-- | one shared side and one owned side. `+→×` is the one shape where both
-- | readings type — owned fields completed from retention, or the
-- | copairing — and the library takes the copairing: with owned inputs
-- | one operand runs per occurrence, so owned outputs would need the
-- | sibling's fields retained and a gate to wait on them (it was that
-- | until 2026-10-04).
-- |
-- | The constraint vocabulary below spells the two obligations out per
-- | side — on an **input** side, where each label's value comes from; on
-- | an **output** side, who may produce it. A shared side is **one row**,
-- | written as one row variable and no class (an operand's business
-- | functions are typed at that row, guardrails L18; the `+→+` output is
-- | one row for the same reason, 2026-10-07); ownership is exclusive
-- | (`ExclusiveRows`), and at `×→+` the union `OwnedVariantOutputs`
-- | computes — an emitter is closed to its case, `Cons l a () v`, an
-- | action to its outcomes, so a case two operands emit and a handler for
-- | a case nothing emits are compile errors (the `×→+` output was one
-- | shared row from 2026-10-15 to 2026-11-15). Every shared side is open
-- | on the leaf and closed by the owning side, and a merge signature is
-- | its owned side's bundle and its shared side's one row.
-- |
-- | `Data.Profunctor.Keyed` extends the family one step past rows: rows
-- | are the finitary μ-free fragment of the container grammar, and `Array`
-- | is one `μ` later — the keyed square, one class per shape, in a root
-- | of its own (`extras/keyed-profunctor`) that imports nothing from this
-- | one.
-- |
-- | ## Two operations on a diagonal
-- |
-- | Rows are ordered by **definiteness**: a record is more definite with
-- | more fields, a variant with fewer cases. On the two diagonal shapes
-- | the algebra offers two operations, and they relate to this order
-- | differently:
-- |
-- |   * **Composition refines.** `>>>` along a diagonal, over the words
-- |     the shape modules export, is monotone in definiteness: a focus
-- |     (`focusField`, `focusCase`) keeps it, an introducer raises it —
-- |     `onField @l` adds a field to the row, `onCase @l` eliminates a
-- |     case from it, the same move read in the two row forms. Nothing
-- |     here lowers it: dropping a field or admitting a case is a free
-- |     map (`lcmap`/`rmap` of a row function), no component.
-- |   * **A merge re-presents.** The pairing at a record input yields a
-- |     record of whatever its operands produce from the shared row; the
-- |     copairing at a variant input yields a variant of whatever its arms
-- |     return. Neither is monotone: a merge states a new row in terms of
-- |     the old, dropping and creating labels at once.
-- |
-- | The two differ in what leaves. A copairing returns one shared row
-- | from every arm, so a bare variant-input merge loses nothing. A
-- | pairing's output is owned, so a bare record-input merge yields the
-- | owned labels and not the fed row; the row rides beside such a block
-- | only under the diagonal — `Strong`'s `first` with the fed row as the
-- | background, the lens whose getter is identity. `onField @l` is exactly
-- | that over one producer, and refinement at `×→×` is re-presentation
-- | under the diagonal. On the mixed shapes neither operation has a
-- | reading: an arrow between the row forms is a replacement by kind.
-- |
-- | ## The shared floor
-- |
-- | What every shape's module (`Data.Profunctor.Row.*`) stands on:
-- |
-- |   * **row-constraint vocabulary** — `ExclusiveRows` (disjoint
-- |     partition: variant inputs, record outputs), `DispatchableVariants`
-- |     (runtime tag evidence for variant dispatch), `MergeableRecords`
-- |     (the **runtime-exactness** evidence the gated merge uses to trim
-- |     operand emissions to their declared output rows, `exactRow`).
-- |   * **the split** — `splitVariant`, the plain row function the `+→+`
-- |     merge dispatches with (a case into the focus or the background).
-- |   * **one-sided placements** — every word constraining a single side,
-- |     so that no shape module needs another's: the closed-singleton
-- |     halves `atField`/`toField` and `atCase`/`toCase`, and the
-- |     normalization `settled`.
-- |
-- | Everything needs only `Profunctor`; the strengths
-- | (`Strong`/`Choice`/`Resolving`/`Retaining`) and the merges build above.
-- |
-- | ## The laws
-- |
-- | Six statements, stated here once and read at each shape in the four
-- | shape modules (`RecordToRecord`'s "The two laws" and "The merge at
-- | `×→×`", "Laws at `×→+`" and its siblings). A **script** is a finite
-- | interleaving of registration, feeds (`feed x`, at a record input),
-- | occurrences (`occur e`, at a variant input) and inner firings; an
-- | **emission** is an output on the boundary channel; a **step** is one
-- | feed's synchronous cascade; `≈` is equality of boundary emission
-- | streams under every script — up to stutter (consecutive duplicates)
-- | on a record channel, exact on a variant channel; `⊑` is "emits a
-- | subsequence of, under every script". A record is **knowledge** (a
-- | value between inputs), a variant an **event** (none).
-- |
-- | **Component laws** — what a component `w` owes its carrier. Both are
-- | obligations of a **record input**: a record input is shared, one feed
-- | reaches every operand of a merge, so the boundary can be owed at most
-- | one thing back. A variant input is dispatched to one owner and owes
-- | nothing. The type cannot carry either law, so they are the protocol a
-- | vocabulary provider discharges at its leaves.
-- |
-- |   1. **Repetition.** `feed x ; feed x ≈ feed x`.
-- |   2. **Answer.** Every `feed x` is answered within its step:
-- |      at `×→×` by a row — at least one emission, every emission of the
-- |      step equal to the step's last (no torn row), and counting
-- |      renderings rather than up to stutter, exactly one;
-- |      at `×→+` by nothing — a feed arms an emitter and never fires it.
-- |
-- | The two halves of law 2 differ in **reach**. The `×→+` half is a law
-- | of every `×→+` stage however it is built: `>>>` keeps it, since a
-- | `+→+` never originates an occurrence and a `×→×` stage before the
-- | emitter only feeds it. The `×→×` half is a **leaf** law, kept by the
-- | merges (5), by `>>>` of answering stages and by the `×→×` words, and
-- | **lost where the route passes through a variant**: `emitter >>> fold`
-- | is `×→×` by type and releases on occurrences, never on a feed. Every
-- | app's loop body is that stage, and it is lawful — as a knot's body,
-- | and anywhere after what must show at mount — owing only that whatever
-- | it releases is a whole row. So the type says a stage's shape, not
-- | whether it answers: a stage answers iff its route stays at `×`.
-- |
-- | **Merge laws** — for each of the four merge classes, `m = merge w1 w2`
-- | and `π_k` the projection of the merge's input onto
-- | operand `k`: the whole row at a record input, the occurrences of `k`'s
-- | own cases at a variant input.
-- |
-- |   3. **Symmetry and associativity.** `merge w1 w2 ≈ merge w2 w1`;
-- |      `merge (merge w1 w2) w3 ≈ merge w1 (merge w2 w3)`. No unit law
-- |      is stated: a merge is a commutative semigroup.
-- |   4. **Projection.** Each operand sees exactly its projection and
-- |      counts exactly at its declared labels: the inner feed stream of
-- |      `w_k` under `m` is `π_k` of `m`'s boundary input stream — a
-- |      sibling's emission never reaches it — and
-- |      `merge w1 w2 ≈ merge (exact w1) w2`, `exact` trimming an emission
-- |      to the operand's declared output labels: a trim where the operands
-- |      own their outputs, the identity where they share one output row,
-- |      since there an operand's labels are the whole row.
-- |   5. **Preservation.** If `w1` and `w2` satisfy 1 and 2, so does `m`.
-- |   6. **Monotonicity.** `w1 ⊑ w1'` implies `merge w1 w2 ⊑ merge w1' w2`.
-- |
-- | Read at the four shapes — the slots the shapes differ in:
-- |
-- | ```
-- |                 ×→×               ×→+             +→+                     +→×
-- | --------------  ----------------  --------------  ----------------------  ---------------------
-- | 1 repetition    owed              owed            —                       —
-- | 2 answer        a row, once       nothing         —                       —
-- | 3 symmetry,     the same at every shape
-- |   associativity
-- | 4 π_k           whole row         whole row       own cases               own cases
-- |   exact         trim              identity        identity                identity
-- | 5 preservation  of 1 and 2        of 1 and 2      vacuous                 vacuous
-- | 6 monotonicity  the same at every shape
-- | ```
-- |
-- | `exact` is the identity at the three shapes that need no trim: a
-- | variant carries its one tag, so an operand's case enters the merged
-- | row as it is (`×→+`, where the row is the operands' union, and
-- | `+→+`, where it is shared), and at `+→×` every operand releases the
-- | whole row, so no sibling owns a field it could shadow. Only `×→×`
-- | owns fields, and there the trim is `exactRow`, the runtime evidence
-- | `OwnedRecordOutputs` carries, so an operand's stale runtime copy of a
-- | sibling's field never shadows the sibling. Law 2's liveness half is a
-- | **leaf** law (above): a stage may refine it in time (the gather gate
-- | releases once every element has spoken), by 6 the merge refines with
-- | it, and a route through a variant does not owe it. 5 is conditional
-- | on its operands for the same reason: a merge of answering operands
-- | answers; one with an event-driven operand releases on that operand's
-- | occurrences. `{}` is always known, so a `{}`-input component counts
-- | registration as its feed (`announce`, the point). A **pointed**
-- | component at any input — a source — releases at registration too,
-- | before any feed: the laws bound what a feed is owed, not what
-- | registration carries, and that release is what primes a gate. A
-- | display is a stage that answers with the row it shows.
-- |
-- | **What is not a law here.** That an emitted `{ | o }` is whole is the
-- | type. That `focusField @l` re-attaches the background, that an emitter
-- | replays the row last fed (`joined`), that `settled`'s normalizer is
-- | idempotent are laws of those words, stated at them. That an occurrence
-- | twice is two, that a handler answers any number of times, that a fold
-- | releases when its state allows, is the absence of a quotient at a
-- | variant input, not an obligation. Broadcast, dispatch, gate and
-- | passage are how `PUI` satisfies 3–6 (below), not what the classes
-- | demand.
-- |
-- | **How `PUI` discharges them.** Input, law 4's first half: broadcast in
-- | one step at `×`, dispatch to the one owner at `+`. Output: at `×→×`,
-- | where the operands own fields of one row, the gate `PUI.Gate.gateStep`
-- | over the owned field labels as participants — retain each field's
-- | last value, release the row once every owned field is known, once per
-- | step; before that withhold, and **drop** rather than delay; at `+→×`,
-- | where each operand releases the whole shared row, the copairing —
-- | forward each release as it occurs; at `+` passage — each emission
-- | exits as it occurs, nothing retained. The gate is the one canonical
-- | way to pair two streams into a stream of pairs, so it appears exactly
-- | where a row is assembled from several operands — the broadcast merge,
-- | and the container action's `Array b`, gathered by the same machine
-- | over the fed keys as labels (`Data.Profunctor.Keyed.Acting`) — and a
-- | zero-field side enrols no participant, so it is born satisfied.
-- | Counting renderings a gated merge is premonoidal — interchange at the
-- | inner surfaces holds as `⊑` — and counting channels monoidal; at the
-- | boundary interchange holds on the nose because a feed is one step.
-- | Since operands share one input row, interchange is stated with the
-- | projections explicit: `merge (f >>> h) (g >>> k)` against `merge f g
-- | >>> merge (π₁ h) (π₂ k)`, `π` the projection (`lcmap`) of the middle
-- | row onto each second stage's input. Starvation reads off the laws: a
-- | gated merge silent after every owned field has been fed has an
-- | operand breaking 2; one silent before that has an unprimed owned
-- | field (`with`, `seeded`, or a source, pointed by construction).
-- |
-- | **Coverage.** Laws 3, 4's input half and 6 at every shape, 4's `exact`
-- | at `×→×` (the one shape where it is not the identity) and the gate's
-- | conformance to its pure step are checked over every script to a bound
-- | in test/Exhaustive.purs — complete, since the gate is a
-- | data-independent machine with finite control; so is 5 wherever it has
-- | content (repetition and the one untorn release per feed at `×→×`;
-- | repetition and arming at `×→+`, over `joined` emitters). The
-- | component laws at each shape's own wire or source, the `{}` clauses
-- | and the `looped` contrast are named probes in test/Main.purs, each
-- | carrying its law and shape (`repetition ×→×`, `answer ×→+`,
-- | `projection +→+`, `monotonicity at +→×`).
module Data.Profunctor.Row
  ( class ExclusiveRows
  , splitVariant
  , class DispatchableVariants
  , class MergeableRecords
  , class FieldNames
  , class OwnedVariantInputs
  , class OwnedRecordOutputs
  , class OwnedVariantOutputs
  , class DisjointLabels
  , class LabelAbsent
  , class LabelAbsentK
  , class LabelsDoc
  , class NoDuplicateLabels
  , class NoDuplicateLabelsK
  , class RowLabels
  , exactRow
  , fieldNames
  , rowLabels
  , atField
  , toField
  , atCase
  , toCase
  , settled
  , class JoinedCases
  , Or
  , type (+)
  )
  where

import Prelude (identity, (<<<), (<>))

import Data.Profunctor (class Profunctor, lcmap, rmap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Variant (class Contractable, case_, contract, inj, on)
import Effect.Exception.Unsafe (unsafeThrow)
import Data.Variant.Internal (class VariantTags)
import Prim.Ordering (Ordering, LT, EQ, GT)
import Prim.Row (class Cons, class Lacks, class Nub, class Union) as Row
import Prim.RowList (class RowToList, RowList)
import Prim.RowList (Cons, Nil) as RL
import Prim.Symbol (class Append, class Compare) as Symbol
import Prim.TypeError (class Fail, Above, Beside, Text)
import Record (get, insert) as Record
import Record.Builder (Builder)
import Record.Builder (buildFromScratch, insert) as Builder
import Type.Proxy (Proxy(..))

-- =====================================================================
-- Row-constraint vocabulary
-- =====================================================================

-- r1 and r2 are disjoint; their union is r.
class ExclusiveRows :: forall k. Row k -> Row k -> Row k -> Constraint
class
  ( Row.Union r1 r2 r
  , Row.Union r2 r1 r
  ) <= ExclusiveRows r1 r2 r

instance
  ( Row.Union r1 r2 r
  , Row.Union r2 r1 r
  ) => ExclusiveRows r1 r2 r

-- Variants r1 and r2 carry runtime tag info for dispatch.
-- Witness lists: r1l = RowToList r1, r2l = RowToList r2.
class DispatchableVariants :: forall k1 k2. Row k1 -> Row k2 -> RowList k1 -> RowList k2 -> Constraint
class
  ( RowToList r1 r1l
  , VariantTags r1l
  , RowToList r2 r2l
  , VariantTags r2l
  ) <= DispatchableVariants r1 r2 r1l r2l

instance
  ( RowToList r1 r1l
  , VariantTags r1l
  , RowToList r2 r2l
  , VariantTags r2l
  ) => DispatchableVariants r1 r2 r1l r2l

-- =====================================================================
-- Runtime exactness
-- =====================================================================

-- | Rebuild a record field-by-field so its **runtime** shape is exactly its
-- | row — no more, no less. A record's type never guarantees its runtime
-- | object carries only the declared labels: a shared record input is one
-- | row every operand is fed whole, so a UI component that echoes or
-- | lens-rebuilds its input emits an object runtime-carrying every field of
-- | the *merged* row while typed at its own slice. The gated merge uses `exactRow` to trim each
-- | operand's emission to its declared output row before the left-biased
-- | `Record.union`, so stale runtime copies of *sibling* fields can never
-- | shadow the siblings' genuine contributions.
exactRow :: forall r rl. RowToList r rl => FieldNames rl r r => { | r } -> { | r }
exactRow r = Builder.buildFromScratch (fieldNames (Proxy @rl) r)

-- | Rows o1 and o2 carry runtime rebuild evidence for the gated merge's
-- | exactness trim (`exactRow`). Witness lists: o1l = RowToList o1,
-- | o2l = RowToList o2 — the `DispatchableVariants` pattern, so the merge
-- | instances can discharge `exactRow`'s constraints from the givens'
-- | superclasses.
class MergeableRecords :: Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( RowToList o1 o1l
  , FieldNames o1l o1 o1
  , RowLabels o1l
  , RowToList o2 o2l
  , FieldNames o2l o2 o2
  , RowLabels o2l
  ) <= MergeableRecords o1 o2 o1l o2l

instance
  ( RowToList o1 o1l
  , FieldNames o1l o1 o1
  , RowLabels o1l
  , RowToList o2 o2l
  , FieldNames o2l o2 o2
  , RowLabels o2l
  ) => MergeableRecords o1 o2 o1l o2l

-- | `RowList`-indexed worker for `exactRow`: copies exactly the listed
-- | labels out of `from` into a freshly built record.
class FieldNames :: RowList Type -> Row Type -> Row Type -> Constraint
class FieldNames rl from to | rl -> to where
  fieldNames :: Proxy rl -> { | from } -> Builder {} { | to }

instance FieldNames RL.Nil from () where
  fieldNames _ _ = identity

instance
  ( IsSymbol l
  , Row.Cons l a fromRest from
  , Row.Cons l a toRest to
  , Row.Lacks l toRest
  , FieldNames rl from toRest
  ) => FieldNames (RL.Cons l a rl) from to where
  fieldNames _ r = Builder.insert (Proxy @l) (Record.get (Proxy @l) r) <<< fieldNames (Proxy @rl) r

-- | Reify a `RowList`'s labels as runtime strings — the evidence the gated
-- | merges' **starvation diagnostics** use to *name* the fields a gate is
-- | still waiting for (the compile-time sibling of `FieldNames`, which
-- | copies the fields' values).
class RowLabels :: forall k. RowList k -> Constraint
class RowLabels rl where
  rowLabels :: Proxy rl -> Array String

instance RowLabels RL.Nil where
  rowLabels _ = []

instance (IsSymbol l, RowLabels rest) => RowLabels (RL.Cons l a rest) where
  rowLabels _ = [ reflectSymbol (Proxy @l) ] <> rowLabels (Proxy @rest)

-- =====================================================================
-- Side vocabulary: one constraint per merge side
-- =====================================================================
--
-- The four merges' constraints factor exactly by side (guardrails L4;
-- the header above): a shared side is one row variable and no class,
-- runtime label evidence appears only where the merge's action is
-- label-driven (dispatch, union), and each merge signature is its owned
-- side's bundle and its shared side's row:
--
--   recordToRecord   : one input row `i`  + OwnedRecordOutputs
--   recordToVariant  : one input row `i`  + OwnedVariantOutputs
--   variantToVariant : OwnedVariantInputs + one output row `o`
--   variantToRecord  : OwnedVariantInputs + one output row `o`
--
-- The one repeated variable carries the context's row down into every
-- operand, so an operand's owned evidence (a whole-row editor, a
-- collection item) never sees an open row.
--
-- **What a shared input side obliges.** A shared record input is a
-- *broadcast*: one feed reaches both operands, so both may answer it. That
-- is the sole cause of the two feed laws, and it states them as one
-- sentence — **one feed in, at most one thing out, and if it is a record,
-- a whole one** — differentiated only by what the output side can carry:
--
--   * output `×` — one thing, whole: the gated merge batches the broadcast
--     and releases **once** (`steppedFeed` on the carrier), so a feed
--     changing several fields never emits a torn row.
--   * output `+` — one thing: an operand must not turn a feed into an
--     occurrence (no synchronous **event** echo), or the pass-through
--     broadcast would manufacture a second emission.
--
-- An exclusive variant input carries neither obligation: `DisjointLabels`
-- gives every case exactly one handler, so a feed is *dispatched*, not
-- broadcast, and exactly one operand answers — nothing to tear, nothing
-- to duplicate. The input side says whether the obligation exists, the
-- output side what discharges it; `variantToRecord` separates them:
-- dispatched input, so no broadcast to batch, and a record output each
-- operand releases whole, so nothing to assemble — it neither gates nor
-- retains.

-- =====================================================================
-- Custom diagnostics
-- =====================================================================
--
-- A duplicated label on an owned merge side otherwise dies deep inside the
-- exactness evidence as an anonymous `Lacks` failure. This detector
-- walks both label lists and, on the first shared
-- label, fails with a message that *names* it — and, so the offending
-- operand can be found at a glance, renders **both operands' full label
-- sets** into the error via `LabelsDoc`.

-- | Render a `RowList`'s labels as one type-level `Symbol` — `"a, b, c"` —
-- | for use inside `Fail` messages (the `Text`-level sibling of
-- | `RowLabels`).
class LabelsDoc :: forall k. RowList k -> Symbol -> Constraint
class LabelsDoc rl s | rl -> s

instance LabelsDoc RL.Nil ""
else instance LabelsDoc (RL.Cons l a RL.Nil) l
else instance (LabelsDoc rest s, Symbol.Append ", " s s', Symbol.Append l s' out) => LabelsDoc (RL.Cons l a rest) out

-- The walker threads the *original* two lists alongside (callers pass the
-- lists twice: `DisjointLabels l1 l2 l1 l2`), so the failure instance can
-- render both operands' complete label sets.
class DisjointLabels :: forall k1 k2. RowList k1 -> RowList k2 -> RowList k1 -> RowList k2 -> Constraint
class DisjointLabels walk l2 own other

instance DisjointLabels RL.Nil l2 own other
instance (LabelAbsent l l2 own other, DisjointLabels rest l2 own other) => DisjointLabels (RL.Cons l a rest) l2 own other

class LabelAbsent :: forall k1 k2. Symbol -> RowList k2 -> RowList k1 -> RowList k2 -> Constraint
class LabelAbsent l rl own other

instance LabelAbsent l RL.Nil own other
instance (Symbol.Compare l l' ord, LabelAbsentK ord l rest own other) => LabelAbsent l (RL.Cons l' a rest) own other

class LabelAbsentK :: forall k1 k2. Ordering -> Symbol -> RowList k2 -> RowList k1 -> RowList k2 -> Constraint
class LabelAbsentK ord l rest own other

instance
  ( LabelsDoc own ownDoc
  , LabelsDoc other otherDoc
  , Fail
      ( Above
          (Beside (Beside (Text "Two merge operands own the label \"") (Text l)) (Text "\"."))
          (Above
            (Beside (Beside (Beside (Beside (Text "One operand owns { ") (Text ownDoc)) (Text " }, the other { ")) (Text otherDoc)) (Text " }."))
            (Above
              (Text "On an owned merge side each label belongs to exactly one operand: every record-output field has ONE producer, every variant-input case has ONE handler, every emitted case has ONE emitter.")
              (Text "Look for the label written twice in this `do` block.")))
      )
  ) => LabelAbsentK EQ l rest own other
instance LabelAbsent l rest own other => LabelAbsentK LT l rest own other
instance LabelAbsent l rest own other => LabelAbsentK GT l rest own other

-- The same defect can also surface *within* one operand's inferred row:
-- unification can build a single row carrying a label twice (e.g. the tail
-- of a `do` block against a pinned total row). `RowToList` sorts, so
-- duplicates are adjacent — one pass catches them; the original list rides
-- along (callers pass the list twice: `NoDuplicateLabels rl rl`) so the
-- failure names the whole row.

class NoDuplicateLabels :: forall k. RowList k -> RowList k -> Constraint
class NoDuplicateLabels walk orig

instance NoDuplicateLabels RL.Nil orig
else instance NoDuplicateLabels (RL.Cons l a RL.Nil) orig
else instance (Symbol.Compare l l' ord, NoDuplicateLabelsK ord l (RL.Cons l' b rest) orig) => NoDuplicateLabels (RL.Cons l a (RL.Cons l' b rest)) orig

class NoDuplicateLabelsK :: forall k. Ordering -> Symbol -> RowList k -> RowList k -> Constraint
class NoDuplicateLabelsK ord l rest orig

instance
  ( LabelsDoc orig origDoc
  , Fail
      ( Above
          (Beside (Beside (Text "A merge operand's row owns the label \"") (Text l)) (Text "\" twice."))
          (Above
            (Beside (Beside (Text "The row is { ") (Text origDoc)) (Text " }."))
            (Above
              (Text "On an owned merge side each label belongs to exactly one operand: every record-output field has ONE producer, every variant-input case has ONE handler, every emitted case has ONE emitter.")
              (Text "Look for the label written twice in this `do` block.")))
      )
  ) => NoDuplicateLabelsK EQ l rest orig
instance NoDuplicateLabels rest orig => NoDuplicateLabelsK LT l rest orig
instance NoDuplicateLabels rest orig => NoDuplicateLabelsK GT l rest orig

-- | A merge's **variant-input side**: every case has exactly one handler
-- | (disjoint rows), and routing a value to its handler is label-driven —
-- | `DispatchableVariants` supplies the runtime tags `contract` compares.
class OwnedVariantInputs :: Row Type -> Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( NoDuplicateLabels i1l i1l
  , NoDuplicateLabels i2l i2l
  , DisjointLabels i1l i2l i1l i2l
  , ExclusiveRows i1 i2 i
  , DispatchableVariants i1 i2 i1l i2l
  ) <= OwnedVariantInputs i1 i2 i i1l i2l

instance
  ( RowToList i1 i1l
  , RowToList i2 i2l
  , NoDuplicateLabels i1l i1l
  , NoDuplicateLabels i2l i2l
  , DisjointLabels i1l i2l i1l i2l
  , ExclusiveRows i1 i2 i
  , DispatchableVariants i1 i2 i1l i2l
  ) => OwnedVariantInputs i1 i2 i i1l i2l

-- | A merge's **record-output side**: every field has exactly one producer
-- | (disjoint rows), and combining contributions is label-driven —
-- | `MergeableRecords` supplies the runtime field names `exactRow` trims
-- | with before the gates' union.
class OwnedRecordOutputs :: Row Type -> Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  , ExclusiveRows o1 o2 o
  , MergeableRecords o1 o2 o1l o2l
  ) <= OwnedRecordOutputs o1 o2 o o1l o2l

instance
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  , ExclusiveRows o1 o2 o
  , MergeableRecords o1 o2 o1l o2l
  ) => OwnedRecordOutputs o1 o2 o o1l o2l

-- | A merge's **variant-output side** under the pairing (`×→+`): every
-- | case has exactly one emitter (disjoint rows), and the merged row is
-- | exactly the cases its operands emit — so a block of emitters lists
-- | the events that can occur, a case written twice is the detector's
-- | error, and a handler for a case nothing emits does not unify. No
-- | runtime evidence: a variant carries its one tag, so an operand's
-- | emission enters the merged row as it is.
class OwnedVariantOutputs :: Row Type -> Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  ) <= OwnedVariantOutputs o1 o2 o o1l o2l | o1 o2 -> o o1l o2l

-- The merged row is the operands' union with its duplicates removed, so
-- that a case two operands emit reaches the detector above and is named,
-- where a bare `Union` against a row the handlers have already fixed
-- would fail first, as an anonymous mismatch at the handlers.
instance
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  , Row.Union o1 o2 u
  , Row.Nub u o
  ) => OwnedVariantOutputs o1 o2 o o1l o2l

-- =====================================================================
-- One-sided placements: a word constraining one side lives here
-- =====================================================================

-- | Dispatch a shot into the focused sub-variant or the background — a
-- | plain row function, no profunctor in sight, which is why it sits on the
-- | floor rather than in a shape module; the `+→+` merge splits with it.
splitVariant
  :: forall v1 b v
   . ExclusiveRows v1 b v
  => Contractable v v1
  => Contractable v b
  => [ | v ]
  -> Either [ | v1 ] [ | b ]
splitVariant v = case contract v of
  Just f -> Left f
  Nothing -> case contract v of
    Just b -> Right b
    Nothing -> unsafeThrow "splitVariant: case in neither focus nor background"

-- | Adopt a bare-input component as the reader of input field `l`, the
-- | rest of the row open: the field is read from whatever record holds it
-- | (`Cons l a b r`), as `toCase` injects into whatever variant does.
atField :: forall @l p a b c r. IsSymbol l => Row.Cons l a b r => Profunctor p => p a c -> p { | r } c
atField = lcmap (Record.get (Proxy @l))

-- | Emit a component's bare output as field `l`.
toField
  :: forall @l p a c r
   . IsSymbol l
  => Row.Cons l a () r
  => Profunctor p
  => p c a
  -> p c { | r }
toField = rmap (\a -> Record.insert (Proxy @l) a {})

-- | Adopt a bare-input component as the owner of input case `l`.
atCase :: forall @l p a b v. IsSymbol l => Row.Cons l a () v => Profunctor p => p a b -> p [ | v ] b
atCase = lcmap (on (Proxy @l) identity case_)

-- | Emit a component's bare output as case `l`, the rest of the row open:
-- | the case sits in whatever row the block shares (`Cons l a b v`, as
-- | every emitter's).
toCase
  :: forall @l p a b c v
   . IsSymbol l
  => Row.Cons l a b v
  => Profunctor p
  => p c a
  -> p c [ | v ]
toCase = rmap (inj (Proxy @l))

-- | Normalize a stage's emissions with an idempotent function over the row.
-- | The normalizer is typed at the stage's row (`{ "°C" :: String, "°F"
-- | :: String } -> { … }`).
settled
  :: forall p r a
   . Profunctor p
  => ({ | r } -> { | r })
  -> p a { | r }
  -> p a { | r }
settled f = rmap f

-- | **The cases a source is joined at**, one label or several: a source
-- | of two outcomes names both, `joined @(l1 + l2)`, since only
-- | every label at once says the source has these cases and no others —
-- | two `joined`s would leave the source's rest open to the block's other
-- | cases. A variant is a sum and `+` lists its summands, in any order and
-- | to any length.
data Or :: forall k. Symbol -> k -> Type
data Or l ls

infixr 5 type Or as +

-- | `JoinedCases ls r v v1`: `v` is exactly the cases `ls` names, and `v1`
-- | holds each of them joined with the row `r`. Decided by the labels
-- | alone.
class JoinedCases :: forall k. k -> Row Type -> Row Type -> Row Type -> Constraint
class JoinedCases ls r v v1

instance
  ( JoinedCases ls r v0 v10
  , Row.Cons l e v0 v
  , Row.Cons l { event :: e, model :: { | r } } v10 v1
  ) =>
  JoinedCases (Or l ls) r v v1
else instance
  ( Row.Cons l e () v
  , Row.Cons l { event :: e, model :: { | r } } () v1
  ) =>
  JoinedCases l r v v1
