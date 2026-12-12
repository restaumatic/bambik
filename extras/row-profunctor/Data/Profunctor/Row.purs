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
-- | **strength**/**co-strength** and a binary **merge** typeclass.
-- |
-- | ```
-- | shape        strength     co-strength    merge
-- | -----------  -----------  -------------  -----------------
-- | p {|a} {|b}  Strong       Costrong **    RecordToRecord *
-- | p [|a] [|b]  Choice       Cochoice       VariantToVariant *
-- | p {|a} [|b]  Resolving *  Coresolving *  RecordToVariant *
-- | p [|a] {|b}  Retaining *  Coretaining *  VariantToRecord *
-- | ```
-- |
-- | `*` marks what this library introduces; the rest is the ecosystem's.
-- | `**`: the raw `unfirst` composite is dead on a gated carrier, so the
-- | knot at this shape needs a starting point — the whole-row `looped`
-- | (`PUI`'s, primed by its first feed) — while the `+` side needs no
-- | class of its own, `unleft` holding raw. The ecosystem's strengths
-- | generate the `Lens` and the `Prism` by Pastro–Street (`Strong`/`Choice`
-- | are lawful Tambara modules); at one label they are `focusField` and
-- | `focusCase` here, written over the merges. The coined strengths carry
-- | no unit or composition coherence (`Data.Profunctor.Resolving`), so
-- | Pastro–Street does not apply to them, and no optic is built over them
-- | or over any co-strength. On the **mixed** shapes the background
-- | *crosses* carriers (`resolve :: p a b -> p (Tuple a c) (Either b c)`),
-- | which is not a Tambara action — hence the coinage, and hence `PUI m`
-- | instances but no `(->)`: `resolve` needs a merge passing both sides'
-- | events (a function answers once), `retain` needs memory (state).
-- |
-- | The coined classes mention no row, so they do not live in
-- | `Data.Profunctor.Row.*`: they follow the ecosystem's layout, one class
-- | per module beside `Strong`/`Costrong`, under the `extras/profunctor`
-- | source root — complements of the ecosystem's family, mentioning no
-- | `PUI`, no row and no carrier. The row layer is a second root,
-- | `extras/row-profunctor`: bambik's own invention, still
-- | carrier-agnostic, with `PUI` one carrier that satisfies it; `src/` is
-- | the UI library, `extras/` the algebra it stands on. The whole-row knot
-- | `looped` and the point it is closed with (`with`, over `announce`) are
-- | the carrier's, in `PUI`: a beginning and feedback are the two things a
-- | timeless carrier lacks, so they are stated where the carrier is, not as
-- | classes.
-- |
-- | What makes such a profunctor a row profunctor is the structure its
-- | shape supports: for each shape a **merge** combining two profunctors
-- | over labelled rows into one over the combined row, symmetric and
-- | associative (*The laws*), with the wire at zero labels for its unit
-- | — every shape a commutative monoid on labelled rows, the labels of
-- | the merged output exactly the labels the operands own.
-- |
-- | **This module is the algebra; the shape modules are its syntax.** The
-- | four merge classes, the constraint vocabulary their sides are stated
-- | in, and every word built on them are here. Each shape module,
-- | `Data.Profunctor.Row.RecordToRecord` and its three siblings, holds
-- | that shape's reading — what it models, the laws read at it — and its
-- | block form, `bind`/`discard`, so that `RecordToRecord.do` writes the
-- | merge as a block: a qualified `do` finds its `bind` by module, the
-- | one reason a shape is a module.
-- |
-- | ## The words
-- |
-- | Each merge has its **unit**, owning nothing, and its **residual
-- | operand**, the wire at one label, `rest`:
-- |
-- | ```
-- | shape        unit                           residual operand
-- | -----------  -----------------------------  ------------------------
-- | p {|a} {|b}  recordToRecordUnit             recordToRecordResidual
-- | p [|a] [|b]  variantToVariantUnit           variantToVariantResidual
-- | p {|a} [|b]  recordToVariantUnit  (method)  recordToVariantResidual
-- | p [|a] {|b}  variantToRecordUnit  (method)  variantToRecordResidual
-- | ```
-- |
-- | and beside the merges, by role and shape:
-- |
-- | ```
-- | shape        focus       at a case  retention  block
-- | -----------  ----------  ---------  ---------  ----------------
-- | p {|a} {|b}  focusField                        recordToRecord
-- | p [|a] [|b]  focusCase                         variantToVariant
-- | p {|a} [|b]                         joined     ownedCases
-- | p [|a] {|b}              unshown              copaired
-- | ```
-- |
-- | and, constraining one side only, the halves `atField`/`toField` and
-- | `atCase`/`toCase` (*The single-label grid*) and `settled`, a
-- | normalization of a stage's output row by a function of it. Each empty
-- | cell is a fact:
-- |
-- |   * **focus** — the pure shapes' strength at one label, written over
-- |     the merge: `focusField @l`, the component merged with the wire
-- |     and re-joined by setting `l` — the leaf lift making every
-- |     label-indexed editor a whole-row citizen — and its variant
-- |     mirror `focusCase @l`, the dialog's. They are the field lens
-- |     (the ecosystem's `prop`) and the case prism at a carrier of the
-- |     merge rather than of `Strong`/`Choice`, which `PUI` does not
-- |     instantiate. A mixed
-- |     strength and every co-strength have **no row form** (below).
-- |   * **unit** — every shape: owning nothing on either side, so
-- |     `merge f unit ≈ f`; its type read off the merge's sides, the
-- |     partner's row where a side is shared, the empty row where it is
-- |     owned. It belongs to the merge, as `mempty` to `Monoid`: on the
-- |     diagonals the class has `Category` above it and the unit is
-- |     `identity` placed at the empty rows (into `{}` at `×→×`, out of
-- |     `[]` at `+→+`); the mixed classes have none and carry their unit
-- |     as a method. `+→×`'s is never fed (no value of `[]` exists), so
-- |     where `p` is a `Category` it is `lcmap case_ identity`; `×→+`'s is
-- |     fed and must emit nothing, and no function maps `{}` (terminal)
-- |     into `[]` (initial), so no wire is it — on `PUI` the silent
-- |     component, which `closed` composes after an application.
-- |   * **residual operand** — every shape: the wire at the one-label row
-- |     `rest`, where a record and a variant are both their payload
-- |     (`[ rest :: c ] ≅ c ≅ { rest :: c }`), so it carries any payload,
-- |     a whole row by nesting; beside it a component is its own strength
-- |     (*Strength and merge*, below). It is the wire, so `Category`'s:
-- |     the echo at every shape, a function needing no class of its own.
-- |   * **at a case** — `unshown @l`, `+→×`'s unit widened to own case
-- |     `l`: the faceless leaf, the status a silent fold opens with (the
-- |     fold itself is `PUI`'s, `fold @l f = unshown @l # folding @l f`).
-- |   * **retention** — one shape only: `×→×`'s strength at `×→+`, the
-- |     record merge of an occurrence source with the wire, carrying the
-- |     fed row out with each occurrence (`joined`, `{ event, model }`),
-- |     the case the source's own and never renamed. A click, whose
-- |     occurrence carries nothing, is `joined` with the `{}` event dropped
-- |     and the case renamed (`PUI.replayed` writes that derivation
-- |     itself). `+→×` has no `Choice` mirror, because `left` would release
-- |     an `Either`, never a record — an event riding beside a record
-- |     output needs `Retaining`'s memory.
-- |   * **block** — what a shape module's `do` is written in: the merge
-- |     itself on the diagonals, and on the mixed shapes a form that asks
-- |     for more than the merge (*A block may ask for more*, below).
-- |   * **no rename column** — a `dimap`-only word relabelling a closed
-- |     singleton on both sides has no reach: its one use is re-labelling
-- |     a component built at a fixed label, which guardrails L3 forbids,
-- |     and a two-sided record↔variant conversion is a classifier, a
-- |     business function.
-- |
-- | What is deliberately *not* here: the seed `with` (no variant-input
-- | shape could mirror it, there being no point at a variant input) and
-- | the knot `looped`, both `PUI`'s; and, on grounds of the row discipline
-- | rather than reach, **every row form of a mixed strength or a
-- | co-strength**. A sub-row focus (a sub-record focused with the rest
-- | escaping as a case, or a sub-variant with the other cases retained as
-- | a field) **narrows** a stage's input and **widens** its output, and a
-- | stage is typed at one row, the row its business function is typed at
-- | (guardrails L18): a sub-record a stage should see is the model's own
-- | nesting under `group @l`, a sub-variant a case a pane adopts. A
-- | per-shape knot (a hidden seeded field, a re-entering case, a fold's
-- | accumulator, an unfold's resume case) is **subsumed** by a model field
-- | under `looped` (guardrails L14). Nor is any coercion a word:
-- | the one reshape the library needs is bare `lcmap (const {})` where
-- | chrome is placed at a row, which *drops* the complement, where a focus
-- | *threads* it.
-- |
-- | ### The single-label grid
-- |
-- | The two focuses and the four halves form one **single-label grid**,
-- | the same three words over records and variants. A closed singleton is its payload (`{ l :: a } ≅ a ≅ [ l ::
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
-- | focus is its two halves, `focusField @l ≈ toField @l <<< atField @l`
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
-- | and an action at the case that starts it).
-- |
-- | ## The merges
-- |
-- | **Every merge has one form**, `p i1 o1 -> p i2 o2 -> p i o`: each
-- | operand at its own input and output, the merge at the whole. What
-- | relates the three on a side is that side's class, and there are two
-- | kinds — **owned** (`OwnedVariantInputs`, `OwnedRecordOutputs`: the
-- | parts are disjoint and the whole is their union) and **shared**
-- | (`SharedRecordInputs`, `SharedVariantOutputs`: the three are one
-- | row). A side's kind is decided by its position and its tensor alone,
-- | never by the shape — a record is shared going in and owned coming
-- | out, a variant owned going in and shared coming out — so a merge's
-- | signature is its two sides:
-- |
-- | ```
-- | shape  merge             input    output
-- | -----  ----------------  -------  ------
-- | ×→×    recordToRecord    shared   owned
-- | ×→+    recordToVariant   shared   shared
-- | +→+    variantToVariant  owned    shared
-- | +→×    variantToRecord   owned    owned
-- | ```
-- |
-- | A **record input is shared**: a record can be copied, so every
-- | operand is fed the whole row. A **record output is owned**: a field
-- | has no way to merge two values, so each has exactly one producer. A
-- | **variant input is owned**: a case cannot be copied, so each has
-- | exactly one handler. A **variant output is shared**: the operands
-- | agree on one row and any of them may emit any of its cases. These
-- | are also the two positions where an operand may leave the rest of
-- | its row open — "I read these fields", "I emit these cases" — which
-- | is how operands overlap without naming each other, the merge's
-- | equality fixing the tail.
-- |
-- | **A block may ask for more.** Two of the four
-- | qualified-do blocks are not their shape's merge taken bare:
-- |
-- |   * `RecordToVariant.do` is `ownedCases`, the `×→+` merge with its
-- |     **cases owned** (`OwnedVariantOutputs`): each emitter closed to
-- |     the cases it emits and injected into their union, a free map. The
-- |     merge would let two emitters share a case; the block does not, so
-- |     it lists exactly the events that can occur.
-- |   * `VariantToRecord.do` is `copaired`, **`+→+`'s merge at a one-case
-- |     variant**: each fold's release is wrapped as one case, merged
-- |     over that shared row and unwrapped. A loop's folds are one per
-- |     event and each releases the step to the whole next model, so they
-- |     share their output, which `+→×`'s own merge does not allow.
-- |
-- | ### The tensor law
-- |
-- | The table above is what the four classes carry; this is what a merge
-- | of a shape **is**. The four shapes have a strength each, the two
-- | tensors chosen once per side, and a strength puts a component beside
-- | a bystander `c`. A shape's **tensor** has its strength's type with a
-- | second component where the bystander stood, **both sides owned**:
-- |
-- | ```
-- | shape  strength   p a b ->              tensor of p a b and p c d
-- | -----  ---------  --------------------  -------------------------
-- | ×→×    Strong     p (a × c) (b × c)     p (a × c) (b × d)
-- | ×→+    Resolving  p (a × c) (b + c)     p (a × c) (b + d)
-- | +→+    Choice     p (a + c) (b + c)     p (a + c) (b + d)
-- | +→×    Retaining  p (a + c) (b × c)     p (a + c) (b × d)
-- | ```
-- |
-- | **A shape's merge has its tensor's type, up to free maps and nothing
-- | else.** The strength says what the merge's type is and which sides it
-- | may share; it does not build the merge. Two strengths composed
-- | (`first f >>> second g`) feed one operand what the other lets
-- | through, which is the merge only on a carrier where the two orders
-- | agree: on an event carrier that is `+→+` alone, where routing keeps
-- | no state, and wherever the shape touches a record the merge is the
-- | carrier's own primitive. There are two free maps: a record is copied (`a → a ×
-- | a`), and a variant of two equal sides collapses (`a + a → a`). So a
-- | **record input may be shared** (every operand fed the whole row) and
-- | a **variant output may be shared** (every operand typed at the one
-- | row). Nothing is free the other way — two records do not make one,
-- | and a value does not choose its own case — so a **variant input is
-- | owned and a record output is owned, always**. Owning is allowed on
-- | every side; sharing on those two only.
-- |
-- | Where sharing is free the shared form and the owned form are one
-- | merge, each written from the other with `lcmap`/`rmap` alone: the
-- | pairing is the tensor under the copy, and the tensor is the pairing
-- | of operands that each read their own part; the copairing is the
-- | tensor followed by the collapse, and the tensor is the copairing of
-- | operands that each emit into their own part. An operand typed at an
-- | open row already does both, which is why the row forms never write
-- | the projection or the injection.
-- |
-- | Read at each shape:
-- |
-- |   * `×→×` — the tensor under the copy: input shared, fields owned.
-- |   * `×→+` — the tensor under the copy, then the collapse: **both
-- |     sides free**, input and output shared.
-- |   * `+→+` — the tensor then the collapse: cases owned, output shared.
-- |   * `+→×` — **no free side**: cases owned in, fields owned out. Its
-- |     merge is the tensor itself.
-- |
-- | The mixed shapes are where the tensor asks the carrier for what plain
-- | functions lack. At `×→+` something must decide which side answers:
-- | no map `a × c → b + d` is fair to both operands, and on an event
-- | carrier **time** decides — whichever source fires. At `+→×` a fed
-- | case produces only its operand's fields: no map `a + c → b × d`
-- | exists at all, and **memory** supplies the rest — the merge keeps
-- | each field's last value and releases the row once every field has
-- | been heard from, which is what makes `Retaining` a Mealy step.
-- |
-- | **Strength and merge: the residual operand.** On the two diagonals
-- | a merge is a `Category`'s (`RecordToRecord` and `VariantToVariant`
-- | have it for a superclass), and its **residual operand** is the wire:
-- |
-- |   * `recordToRecord f identity ≈ first f` and
-- |     `variantToVariant f identity ≈ left f`, the wire at the part of
-- |     the row `f` leaves alone — at one label `rest`,
-- |     `recordToRecordResidual` and `variantToVariantResidual`;
-- |   * at the empty part it is the merge's unit,
-- |     `merge f identity ≈ f`, the first law at an empty residual with
-- |     the strength's own unit law — `recordToRecordUnit` and
-- |     `variantToVariantUnit`.
-- |
-- | So one operand, `identity`, turns a diagonal merge into its strength
-- | and, with nothing to carry, changes nothing; `PUI` has its strengths
-- | only that way, instantiating neither `Strong` nor `Choice`, and the
-- | one-label strengths `focusField`/`focusCase` are written so for any
-- | carrier of the merges. At `+→+` this holds of
-- | any dispatch. At `×→×` it is a statement about when a feed is
-- | answered: a feed releases when **every** owning operand answered it,
-- | so beside the wire, which always answers, the release is `f`'s to
-- | give or withhold, as under `first`. At the mixed shapes no row is at
-- | once a record's and a variant's empty one, so the unit is the
-- | class's own (`variantToRecordUnit`, `recordToVariantUnit`), and the
-- | wire crosses between the forms only at a **one-label** row, where a
-- | variant and a record are both their payload (`[ k :: c ] ≅ c ≅ { k
-- | :: c }`): that is the residual operand. At `+→×` it is the echo
-- | (`variantToRecordResidual`) and `retain f` is the merge of `f`
-- | beside it, on `PUI` literally: a contribution the merge's own
-- | release provoked (the wire
-- | echoing a resume fed back from downstream) is only known, as at `×→×`
-- | a feed's answer waits for the feed. At `×→+` it is the echo too
-- | (`recordToVariantResidual`), each feed emitted as the case, and
-- | `resolve f` is the merge of `f` beside it: every fed state loops at
-- | once, an emission of `f` is done at once. So every strength is its
-- | shape's merge beside the wire, and every co-strength retracts its
-- | strength, `≈ g` — seeded where the loop is dead unprimed.
-- |
-- | The constraint vocabulary below spells the two obligations out per
-- | side — on an **input** side, where each label's value comes from; on
-- | an **output** side, who may produce it. A shared side is **one row**,
-- | its three row variables made one by its class (an operand's business
-- | functions are typed at that row, guardrails L18; the `+→+` output is
-- | one row for the same reason); ownership is exclusive
-- | (`ExclusiveRows`), and in an emitter block the union
-- | `OwnedVariantOutputs` computes — an emitter is closed to its case,
-- | `Cons l a () v`, an action to its outcomes, so a case two operands
-- | emit and a handler for a case nothing emits are compile errors.
-- | Every shared side is open on the leaf and closed by the owning side.
-- |
-- | `Data.Profunctor.Keyed` extends the family one step past rows: rows
-- | are the finitary μ-free fragment of the container grammar, and `Array`
-- | is one `μ` later — the keyed square, one class per shape, in a root
-- | of its own (`extras/keyed-profunctor`) that imports only this module,
-- | where its lens-shaped forms (`actedOf`,
-- | `actedAt`, `actedWithin`, `dispatchedOn`) find their strength.
-- |
-- | ## Two operations on a diagonal
-- |
-- | Rows are ordered by **definiteness**: a record is more definite with
-- | more fields, a variant with fewer cases. On the two diagonal shapes
-- | the algebra offers two operations, and they relate to this order
-- | differently:
-- |
-- |   * **Composition refines.** `>>>` along a diagonal, over the stages
-- |     that pass the row, is monotone in definiteness: a focus (`focusField`,
-- |     `focusCase`) keeps it, a block merged with the wire raises it —
-- |     `recordToRecord block identity` adds the fields the block computes
-- |     to the row, `variantToVariant block identity` eliminates the cases
-- |     the block handles from it, the same move read in the two row
-- |     forms. Nothing here lowers it: dropping a field or admitting a case
-- |     is a free map (`lcmap`/`rmap` of a row function), no component.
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
-- | only as the merge's residual operand, `recordToRecord block
-- | identity`, which is the strength `first` under the diagonal: refinement
-- | at `×→×` is re-presentation beside the wire. On the mixed shapes
-- | neither operation has a reading: an arrow between the row forms is a
-- | replacement by kind.
-- |
-- | ## The constraint vocabulary
-- |
-- | A merge's signature is its two sides' classes: `SharedRecordInputs`
-- | and `SharedVariantOutputs` (the three rows one), `OwnedRecordOutputs`
-- | and `OwnedVariantInputs` (disjoint parts, the whole their union), and
-- | `OwnedVariantOutputs` for an emitter block. Beneath them:
-- | `ExclusiveRows` (the disjoint partition), `DispatchableVariants`
-- | (runtime tag evidence for variant dispatch), `MergeableRecords` (the
-- | **runtime-exactness** evidence the gated merge uses to trim operand
-- | emissions to their declared rows, `exactRow`), `RowLabels` (the field
-- | names a starving gate reports) and the duplicate-label detectors,
-- | whose errors name the label written twice and both operands' labels.
-- | The one-sided words need only `Profunctor`, the diagonal merges
-- | `Category` above it; the strengths (`Strong`/`Choice`/`Resolving`/
-- | `Retaining`) are no classes of this module.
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
-- | **Component laws** — what a component `w` owes its carrier, each read
-- | off the shapes and nothing else. A record is knowledge: restated it
-- | says nothing new, and at an output it is owed current. A variant is
-- | an event: every occurrence counts, so a variant input owes nothing,
-- | and an event has no current value, so a variant output is owed
-- | nothing. Both laws are thus obligations of knowledge carried through,
-- | a **record input read out as a record** (`×→×`); the type cannot
-- | carry either, so they are the protocol a vocabulary provider
-- | discharges at its leaves.
-- |
-- |   1. **Repetition** (knowledge in, knowledge out). At `×→×`
-- |      `feed x ; feed x ≈ feed x`: a repeated feed is no input. At
-- |      `×→+` nothing is owed: an event output reports no knowledge, so
-- |      the shapes say nothing of what a feed, new or repeated, provokes
-- |      there; the wire echoes every feed (`resolve`'s residual operand).
-- |   2. **Answer** (knowledge out). At `×→×` every `feed x` is answered
-- |      within its step by a row — at least one emission, every emission
-- |      of the step equal to the step's last (no torn row), and counting
-- |      renderings rather than up to stutter, exactly one. At `×→+`
-- |      nothing is owed: a feed may fire nothing, or pass what it was fed.
-- |
-- | **Arming** — that a feed fires nothing, so neither a new nor a
-- | repeated one — is therefore no law of `×→+`, and repetition there is
-- | no more than arming: both are the vocabularies' **leaf protocol**,
-- | every emitter firing on a cause outside the channel (a gesture, a tick, an `Aff`
-- | settling). It is what lets the knot re-feed an application's emitters
-- | without firing them, and it is kept by `>>>`, since a `+→+` never
-- | originates an occurrence and a `×→×` stage before the emitter only
-- | feeds it, and by the `×→+` merge, a passage. Law 2 at `×→×` is a
-- | **leaf** law too, kept by the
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
-- |      `merge (merge w1 w2) w3 ≈ merge w1 (merge w2 w3)`, and with
-- |      its unit `merge w unit ≈ w` (*The words*): a merge is a
-- |      commutative monoid, and beside its residual operand a component
-- |      is its strength (above).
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
-- | 1 repetition    owed              nothing owed    —                       —
-- | 2 answer        a row, once       nothing owed    —                       —
-- | 3 symmetry,     the same at every shape
-- |   associativity
-- | 4 π_k           whole row         whole row       own cases               own cases
-- |   exact         trim              identity        identity                identity
-- | 5 preservation  of 1 and 2        of arming       vacuous                 vacuous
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
-- | where the operands own fields of one row, the knowledge gate over
-- | the owned field labels as participants — retain each field's
-- | last value, release the row once every owned field is known, once per
-- | step; before that withhold, and **drop** rather than delay; at `+→×`
-- | the same knowledge without the step, a dispatched input feeding one
-- | operand; in a fold block, where each operand releases the whole
-- | shared step, the copairing — forward each release as it occurs; at
-- | `+` passage — each emission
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
-- | at `×→×` (the one shape where it is not the identity) are checked
-- | over every script to a bound in test/Exhaustive.purs — a bound, not a
-- | sample, since a merge keeps finite control and inspects no payload;
-- | so is 5 wherever it has
-- | content (repetition and the one untorn release per feed at `×→×`;
-- | arming and the repetition it implies at `×→+`, a leaf protocol the
-- | merge keeps, over `joined` emitters). The
-- | component laws at each shape's own wire or source, the `{}` clauses
-- | and the `looped` contrast are named probes in test/Main.purs, each
-- | carrying its law and shape (`repetition ×→×`, `answer ×→+`,
-- | `projection ×→×`), the single-label grid's law among them (`focusField
-- | ≈ toField <<< atField`, and over cases).
module Data.Profunctor.Row
  ( class ExclusiveRows
  , class DispatchableVariants
  , class MergeableRecords
  , class FieldNames
  , class OwnedVariantInputs
  , class SharedRecordInputs
  , class SharedVariantOutputs
  , class OwnedRecordOutputs
  , class OwnedVariantOutputs
  , class DisjointLabels
  , class LabelAbsent
  , class LabelAbsentK
  , class NoDuplicateLabels
  , class NoDuplicateLabelsK
  , class RowLabels
  , exactRow
  , fieldNames
  , rowLabels
  , class RecordToRecord
  , recordToRecord
  , recordToRecordUnit
  , recordToRecordResidual
  , class RecordToVariant
  , recordToVariant
  , recordToVariantUnit
  , recordToVariantResidual
  , ownedCases
  , class VariantToVariant
  , variantToVariant
  , variantToVariantUnit
  , variantToVariantResidual
  , class VariantToRecord
  , variantToRecord
  , variantToRecordUnit
  , variantToRecordResidual
  , copaired
  , atField
  , toField
  , atCase
  , toCase
  , focusField
  , focusCase
  , joined
  , unshown
  , settled
  , class JoinedCases
  , Or
  , type (+)
  )
  where

import Prelude (class Category, const, identity, ($), (<<<), (<>))

import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (case_, inj, match, on)
import Data.Variant.Internal (class VariantTags, VariantRep(..))
import Prim.Ordering (Ordering, LT, EQ, GT)
import Prim.Row (class Cons, class Lacks, class Nub, class Union) as Row
import Prim.RowList (class RowToList, RowList)
import Prim.RowList (Cons, Nil) as RL
import Prim.Symbol (class Append, class Compare) as Symbol
import Prim.TypeError (class Fail, Above, Beside, Text)
import Record (get, insert, set) as Record
import Record.Builder (Builder)
import Record.Builder (buildFromScratch, insert) as Builder
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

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

-- =====================================================================
-- The merge sides: one class per side
-- =====================================================================

-- | A merge's **shared record-input side**: the three rows are one. Every
-- | operand is fed the merge's whole row — the copy, which is free — and
-- | the functional dependencies are what type an operand written at an
-- | open row: knowing any one of the three fixes the others.
class SharedRecordInputs :: Row Type -> Row Type -> Row Type -> Constraint
class SharedRecordInputs i1 i2 i | i1 -> i2 i, i2 -> i1 i, i -> i1 i2

instance SharedRecordInputs i i i

-- | A merge's **shared variant-output side**: the three rows are one.
-- | Every operand is typed at the merge's whole row and may emit any of
-- | its cases — the collapse, which is free.
class SharedVariantOutputs :: Row Type -> Row Type -> Row Type -> Constraint
class SharedVariantOutputs o1 o2 o | o1 -> o2 o, o2 -> o1 o, o -> o1 o2

instance SharedVariantOutputs o o o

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
  ) <= OwnedRecordOutputs o1 o2 o o1l o2l | o1 -> o1l, o2 -> o2l

instance
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  , ExclusiveRows o1 o2 o
  , MergeableRecords o1 o2 o1l o2l
  ) => OwnedRecordOutputs o1 o2 o o1l o2l

-- | An **emitter block's** variant-output side (`ownedCases`, the form
-- | `RecordToVariant.do` is written in; the `×→+` merge itself shares
-- | its output): every case has exactly one emitter (disjoint rows), and the merged row is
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
-- The four merges, and the two blocks that ask for more
-- =====================================================================


-- | The `×→×` merge: the pairing, input shared, fields owned.
class (Profunctor p, Category p) <= RecordToRecord p where
  recordToRecord
    :: forall i1 i2 i o1 o2 o o1l o2l
     . OwnedRecordOutputs o1 o2 o o1l o2l
    => SharedRecordInputs i1 i2 i
    => p { | i1 } { | o1 }
    -> p { | i2 } { | o2 }
    -> p { | i } { | o }

-- | The `×→+` merge: input shared, output shared. With no `Category`
-- | above it the class carries its **unit**, fed anything and emitting
-- | nothing, since an event of no case never occurs: no function maps
-- | `{}` into `[]`, so no wire is it.
class Profunctor p <= RecordToVariant p where
  recordToVariant
    :: forall i1 i2 i o1 o2 o
     . SharedRecordInputs i1 i2 i
    => SharedVariantOutputs o1 o2 o
    => p { | i1 } [ | o1 ]
    -> p { | i2 } [ | o2 ]
    -> p { | i } [ | o ]
  recordToVariantUnit :: forall r o. p { | r } [ | o ]

-- | The `+→+` merge: the copairing, cases owned, output shared.
class (Profunctor p, Category p) <= VariantToVariant p where
  variantToVariant
    :: forall i1 i2 i o1 o2 o i1l i2l
     . OwnedVariantInputs i1 i2 i i1l i2l
    => SharedVariantOutputs o1 o2 o
    => p [ | i1 ] [ | o1 ]
    -> p [ | i2 ] [ | o2 ]
    -> p [ | i ] [ | o ]

-- | The `+→×` merge: cases owned, fields owned — the tensor itself.
-- | With no `Category` above it the class carries its **unit**, owning
-- | no case and no field: never fed, releasing nothing. Where `p` is a
-- | `Category` it is the wire from the empty variant, `lcmap case_
-- | identity`.
class Profunctor p <= VariantToRecord p where
  variantToRecord
    :: forall i1 i2 i o1 o2 o i1l i2l o1l o2l
     . OwnedVariantInputs i1 i2 i i1l i2l
    => OwnedRecordOutputs o1 o2 o o1l o2l
    => p [ | i1 ] { | o1 }
    -> p [ | i2 ] { | o2 }
    -> p [ | i ] { | o }
  variantToRecordUnit :: p [] {}

-- | The `×→+` merge with its **cases owned**: each operand closed to the
-- | cases it emits, injected into the union — the form an emitter block
-- | is written in, for what ownership checks.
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


-- =====================================================================
-- Units and residual operands: the wire at zero labels and at one
-- =====================================================================

-- | The `×→×` **unit**: the wire into `{}` at any row, owning no field.
-- | `recordToRecord f recordToRecordUnit ≈ f`, a gate counting a
-- | contribution of zero fields as none.
recordToRecordUnit :: forall p r. Category p => Profunctor p => p { | r } {}
recordToRecordUnit = lcmap (const {}) identity

-- | The `×→×` **residual operand**: the wire at the one-field row
-- | `{ rest :: c }`, the echo. Beside it a component is its own `first`:
-- | whatever `f` leaves alone rides past as `rest`'s payload
-- | (`focusField`).
recordToRecordResidual :: forall p c. Category p => p { rest :: c } { rest :: c }
recordToRecordResidual = identity

-- | The `+→+` **unit**: the wire entered from the empty variant, never
-- | fed, at any output row. `variantToVariant f variantToVariantUnit ≈ f`.
variantToVariantUnit :: forall p r. Category p => Profunctor p => p [] [ | r ]
variantToVariantUnit = lcmap case_ identity

-- | The `+→+` **residual operand**: the wire at the one-case row
-- | `[ rest :: c ]`, the echo. Beside it a component is its own `left`:
-- | the cases `f` leaves alone ride past as `rest`'s payload
-- | (`focusCase`).
variantToVariantResidual :: forall p c. Category p => p [ rest :: c ] [ rest :: c ]
variantToVariantResidual = identity

-- | The `+→×` **residual operand**: the wire across the one-label row,
-- | `[ rest :: c ] → { rest :: c }`, where a variant and a record are
-- | both their payload; the echo, each case released as the field.
-- | Beside it a component is its own `retain`.
variantToRecordResidual :: forall p c. Category p => Profunctor p => p [ rest :: c ] { rest :: c }
variantToRecordResidual = dimap (on (Proxy @"rest") identity case_) { rest: _ } identity

-- | The `×→+` **residual operand**: the wire across the one-label row,
-- | `{ rest :: c } → [ rest :: c ]`, the echo, each feed emitted as the
-- | case. Beside it a component is its own `resolve`.
recordToVariantResidual :: forall p c. Category p => Profunctor p => p { rest :: c } [ rest :: c ]
recordToVariantResidual = dimap _.rest (inj (Proxy @"rest")) identity

-- =====================================================================
-- One-sided words
-- =====================================================================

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

-- =====================================================================
-- Two-sided words: the strength at one label, the retention, the unit
-- =====================================================================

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
  => Row.Cons l a b r
  => Row.Cons l a' b r'
  => p a a'
  -> p { | r } { | r' }
focusField w = rmap (\o -> Record.set (Proxy @l) o.focus o.rest) $ recordToRecord
  (dimap (Record.get (Proxy @l)) { focus: _ } w)
  (lcmap { rest: _ } recordToRecordResidual)

-- | The strength at one case: a handler of case `l`'s payload lifted to
-- | the whole row, every other case passed by — the merge of the
-- | handler, owning `l` and answering as `l`, with the wire owning every
-- | other case, coerced into the output row (`Cons l a' b v'` places `b`
-- | there; `expand` would need the `Union` the two `Cons` imply). Law: at
-- | the closed singleton `focusCase @l ≈ toCase @l <<< atCase @l`.
focusCase
  :: forall @l p a a' b v v'
   . VariantToVariant p
  => IsSymbol l
  => Row.Cons l a b v
  => Row.Cons l a' b v'
  => p a a'
  -> p [ | v ] [ | v' ]
focusCase w = lcmap (on (Proxy @l) (inj (Proxy @"focus")) (inj (Proxy @"rest") <<< unsafeCoerce)) $ variantToVariant
  (dimap (match { focus: identity }) (inj (Proxy @l)) w)
  (rmap (match { rest: identity }) variantToVariantResidual)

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
-- | renamed — a derivation, so no word of its own (*retention*, above).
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

-- | Case `l`, **unshown**: the faceless `+→×` leaf owning case `l` and
-- | showing nothing of it — `blank` with a name — wherever the case came
-- | from, an emitter or a `+→+` block. It is the status `PUI`'s `fold @l f`
-- | opens with (`fold @l f = unshown @l # folding @l f`), and it declares an
-- | outcome case of an action that is only merged, never folded, where
-- | the merge needs the case named and there is no face to name it
-- | (`unshown @l # action f`). `lcmap (const {}) identity`, like `blank`.
unshown :: forall @l p a v. Row.Cons l a () v => Category p => Profunctor p => p [ | v ] {}
unshown = lcmap (const {}) identity
