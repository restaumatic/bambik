# Bambik

A prototype PureScript library implementing **Profunctor User Interfaces**. A UI component is a profunctor, so the lens that focuses a field is the value that mounts that field's editor into the form. There is no virtual DOM, no global store and no message plumbing.

This file is a map, plus the library's normative rules (*Guardrails*). The map says where each topic is stated once; the *Guardrails* section is itself that one place for MUST / MUST NOT rules and admission gates. Working in this repo, verification, deploy and release follow — each stated once, here.

## Where things are stated

| Topic | Document |
| --- | --- |
| The idea | `README.md` (the entry); `Data.Profunctor.Row`'s header (the algebra in brief); the demos in the order of demo/index.html's *Start here* (the idea in practice). |
| Archive | `doc/presentation-20min.md` — an older talk, kept for archival reasons; it predates the current carrier and vocabulary. |
| Library rules (MUST / MUST NOT) and the admission gates for any new combinator, class, component or demo idiom | Below, under *Guardrails* (L1–L20). A change that breaks a rule is wrong even if it works. **L15** (the demos are the compatibility contract) and **L16** (the import tower) apply to every change. |
| How application code is written, demos included: terms, the four shapes and their names in the app's cycle, the pipeline, app shape, code style | .claude/skills/developing-bambik-apps/writing.md. Read it before writing or reviewing a demo. Its deployed copies are the `#code-style`/`#tracing` notes in demo/index.html and demo/workflow.html; update them when writing.md changes. |
| What each word does, its signature and its laws | the module headers (`npm run api-docs` renders them into `generated-docs/md/`) |
| The algebra: shapes, merges, units, strengths, laws | `Data.Profunctor.Row`'s header; extras/*/README.md for each package |
| The carrier contract | `PUI`'s header, src/PUI.purs |
| A design-system vocabulary: its basis, page setup, exclusives and gaps | its module header, src/PUI/Web/*.purs; interchangeability is guardrail L20 |
| The forked compiler — what it adds and why | doc/variant-sugar.md (the reference for the three sugar forms and their desugarings) |
| The pins and how an application consumes the library | .claude/skills/developing-bambik-apps/bootstrap.md (*Pins*, *Troubleshooting*) — the single source of truth for the fork and variant-library versions. |
| Tracing and the starvation watchdog | .claude/skills/developing-bambik-apps/writing.md, *When it does not propagate* |
| Each tool's usage | the header comment of its script (see *Verification*) |
| The demo registry and naming conventions (one app per directory, twins, module names) | the header of scripts/demos.mjs |
| Demo page chrome | the header of demo/page.js |
| The reading order through the demos | demo/index.html, *Start here* |
| 7GUIs | doc/7guis-comparison.md |
| Diner and the benchmark | doc/benchmark-plan.md; `Diner.Service`'s header |
| Upstreaming the coined strength classes (`Resolving`/`Coresolving`/`Retaining`/`Coretaining`) to `purescript/purescript-profunctor` | doc/profunctor-upstream-plan.md — the single-PR plan: governance, the case to make, code changes required, PR mechanics. |
| Terms | application: .claude/skills/developing-bambik-apps/writing.md, *Terms*; library: below, *Terms* |
| History | the git log, and up to 2026-11-19 `git show 14be75ce:CHANGELOG.md`. Notes on removed features go only in commit messages. |

## Source map

- **src/PUI.purs**: the carrier `PUI`, the knot `looped`, the host-neutral vocabulary, and the plumbing the vocabularies build on (its export list keeps them apart).
- **src/PUI/Web.purs** (+ .js): the DOM carrier and the element-neutral web vocabulary.
- **src/PUI/Web/HTML.purs**, **SVG.purs**: the plain-HTML floor and SVG.
- **src/PUI/Web/{MDC2,MDC3,Shoelace,Fluent,Bootstrap}.purs** (+ .js): the design-system vocabularies.
- **extras/**: the algebra under the carrier, in five packages (row-profunctor, keyed-profunctor, profunctor, variant, record), each but variant with a README.md.
- **test/**: Main.purs (the laws), Exhaustive.purs (bounded exhaustive check of the merges), Observing.purs (probe handles).
- **demo/7guis/**, **demo/nguis/**: the demo suites. **demo/laws/**: the leaf-law benches. **demo/diner/**: the Diner application.
- **scripts/**: the demo registry, bundler, dev server, checks, smoke tests, part tests and benchmark.

## Reading order

**For a new contributor reading the library front-to-back:**

1. `README.md` — entry and pitch.
2. `doc/variant-sugar.md`, then `.claude/skills/developing-bambik-apps/writing.md`'s *Terms* and *Terms* below — the notation and the terms the files that follow use without defining them.
3. `extras/row-profunctor/Data/Profunctor/Row.purs` header — the algebra in brief.
4. `src/PUI.purs` header — the carrier.
5. `src/PUI/Web.purs` header — the DOM carrier.
6. One design-system vocabulary header (e.g. `src/PUI/Web/MDC3.purs`) — to see the shape.
7. `extras/*/README.md`, in order: `row-profunctor` → `keyed-profunctor` → `profunctor` → `record`. The first two follow directly from step 3; `profunctor` holds the coined classes the Guardrails cite; `record` is a one-function utility.
8. `test/Main.purs` header + `test/Exhaustive.purs` header — together list the laws these two files check (`Main.purs` case by case; `Exhaustive.purs` the merge laws under a bound). The rest of both files is `PureScript` test code, executed by `spago test`, not read.
9. Demos in the order of demo/index.html's *Start here* — the contract made executable.
10. Return to this document, now for *Guardrails* (L1–L20), *Working in this repo*, *Verification*, *Deploying demos*, *Cutting a release* — the map, Source map and Reading order were already read when you arrived.

Script headers (listed under *Verification*) and `demo/page.js` are tool manuals: looked up when the tool is run, not read front-to-back. The snapshot documents under `doc/` (`7guis-comparison.md`, `benchmark-plan.md`, `presentation-20min.md`) are optional one-time reads on no critical path.

**For an agent changing a file:** this document is auto-loaded and carries the *Guardrails*. Then read the module header being edited (PUI / Web / vocabulary / Row / extras) and the demos reaching the surface (the **L15** contract). Fetch `doc/variant-sugar.md` or a tool-script header only if the change calls for it.

## Terms

Application terms (record, variant, label, shape, the four rows and arrows, stage, merge, knot, pane, ocular, decorator, design system, vocabulary) are in `.claude/skills/developing-bambik-apps/writing.md`, *Terms*. Terms known from PureScript or the profunctor ecosystem are not restated. The library adds:

- **registration** — the one moment an instance is wired up: it is handed its output continuation, returns its input leg and allocates its state.
- **feed** / **emission** — a value arriving at a component's input / leaving at its output.
- **step** — one feed and everything it causes synchronously.
- **answer** — what a feed gets back. Within its step, the output's emissions: a record output owes one whole row (law 2), and `unanswering` drops them. After it, the `Aff` the input leg returns, complete when the runs the step started are over (L1).
- **wire** — `identity` as a component: each feed is emitted unchanged.
- **diagonal** / **mixed** — the shapes `}{`, `][` / the shapes `}[`, `]{`.
- **shared** / **owned** — a merge's two sides: a shared side is one row common to every operand; an owned side is split into disjoint parts, one per operand. The input decides which is which.
- **residual operand** — the wire at the label `rest`; a merge beside it is the shape's strength.
- **gate** — holds a record output until every owned field has a value, then keeps the last values.
- **release** — a record output's emission of a whole row, once its gate opens.
- **leaf** — a component a vocabulary builds directly over its host, answering in one shape (`recordToRecordLeaf`, `variantToVariantLeaf`, `eventLeaf`). Each web vocabulary names its own kinds of leaf (L3's table).
- **leaf protocol** — what leaves promise beyond the six laws. **Arming**: an emitter fires on an input from its host or a settled `Aff`, never on a feed.
- **cue** — `PUI Web [] {}` at the head of a chain: never fed, it feeds `{}` once per occasion.
- **probe** — a test component on `PUI Effect`, fired by hand.
- **`≈`** / **`⊑`** — equal emissions under every script (any interleaving of feeds and firings) / emits a subsequence of.

## Guardrails

Normative. Every MUST / MUST NOT is strict: a change that violates one is wrong even if it works. Groundings sit in file headers; precedents name the rejected design, not the date. The git log is the full record.

> A UI component is a profunctor. Everything is structure on the one core type — instances, plain combinators, laws — never machinery beside it.

### L1. One core type.
- Core: `PUI m i o = PUI (m (Registration i o))`, `Registration i o = (o -> Effect (Aff Unit)) -> Effect (i -> Effect (Aff Unit))` — see `src/PUI.purs` header.
- A feed or emission is one synchronous step; its answer completes when the runs it started are over. A component MUST NOT learn a run is over from anything but that answer.
- A component passing a feed or emission on MUST pass the answer back. The registration is the only form: continuation and leg carry the answer.
- Every feature MUST be an instance of a class on `PUI m`, a plain combinator over such, or a law relating them. No runtime beside the type (no scheduler, store, context registry, lifecycle machine).
- Before a bespoke class or combinator is admitted, it MUST be located in standard algebra first; a new concept needs proof of irreducibility. *Rejected:* `Sequencing` (now `Acting`), `synced`/`latch` (now `looped`). *Model proofs:* `looped`, `Resolving`, `Retaining`.

### L2. Carrier polymorphism, honest instances.
- `Data.Profunctor.*` MUST stay carrier-generic; laws MUST be testable on a probe carrier (`PUI Effect`) without a DOM.
- A class MUST NOT be given an instance a carrier cannot honestly support. Missing instances are theorems about the carrier (`(->)` has no `Retaining`, no `Resolving`, no point or knot) and MUST be kept missing.

### L3. The compass is closed: four shapes, and only four.
- Rows come in two shapes, record `{ … }` and variant `[ … ]`, giving four component shapes: `}{`, `}[`, `][`, `]{`. No fifth.
- Every exported component MUST end in one of the four row forms, each side a record or a variant. The sort of each shape and its words sit in `Data.Profunctor.Row`'s header and this doc's history; update both when the table shifts.
- **An ocular is typed at rows** (`Ocular p = p a b -> p a b` for every record or variant `a`, `b` — `RowShaped`); ocular admission law: `ocular (merge w v) = merge (ocular w) v`. A wrapper at any type is a `Decoration`, never exported.
- Shapes are the four arrows of the cycle — narration, interaction, transaction, conclusion — named known/told/asked/done (writing.md, *Terms*). Application docs MUST use these words.
- **Docs speak their layer's words.** A record holds every field at once; a variant holds one case at a time, and a value of it is an **occurrence**. What the knot holds is **the state**; the module beside a view is its **business module**. Prose MUST NOT say *model*, *view model* or *event* (a DOM event stays a DOM event); identifiers keep their names. Below the web vocabularies (algebra, carrier) prose MUST NOT use visual words (view, screen, render, display) or cite leaves, and no layer explains its own words with a higher layer's (the cycle words are the application's):

  | Layer | Its words (each layer also uses those below it) |
  | --- | --- |
  | Algebra (`extras/`) | record, variant, occurrence, shape, merge, operand, owned/shared, unit, residual operand, wire, strength, feed, emission, answer, release, gate |
  | Carrier (`PUI`) | component, registration, run, knot, seed, point, state, emitter (`}[`), handler (`][`), leaf, leaf protocol, arming, and `PUI`'s own words |
  | Web vocabularies | element, ocular, cue, the kinds of leaf (editor, display, status), leaf names, DOM event |
  | Application (writing.md, *Terms*) | known/told/asked/done, narration/interaction/transaction/conclusion, stage (the component on a line), business module, copy function |
- **Diagonals are monotone in definiteness:** a line passes the row or makes it more definite; it MUST NOT lower definiteness. A merge is the other operation. Every diagonal word is in one of three cells per shape — pass, refine, replace — and a new one MUST name its cell.
- Every component is one shape; rows MUST speak the **business label** (the leaf's own type argument). No canonical label (`value`/`clicked`/`event`) in application code. A leaf reading structured data takes a read function; it MUST NOT force the app to name rows by the leaf's private names. No rename adopter (*rejected:* `asField`/`asCase`).
- **Conditions are cases.** No published word may need the app to store a `Maybe`, or a `Boolean` no Boolean editor edits. `Boolean` enters a row only through `checkbox`, `toggleSwitch`, `iconToggle`. *Rejected:* `optioned`.
- **A label is the copy it draws.** Emitters take no `label:` config (two buttons = two cases). Editors take no caption; copy variants ride the primed sibling. A leaf takes no options record unless genuinely needed; optional presentation is a primed sibling. Selector options MUST render in the order written.
- **Anchor invariant:** every view line names exactly one semantic anchor in the anchor's own position. A visible `@"…"` names a row label; copy that is no label is a String value (`staticText`, `topAppBar`, `columnHeader`). An ocular MUST NOT take a label.
- `group @l` is a component, not an ocular. The blind `card` stays only for surfaces that edit nothing; around editors or the whole app it is wrong. **Checkable form:** `grep "focusField\|focusCase" demo/` is empty.

### L4. The merge law.
- One form: every merge takes two operands. **Owned** sides relate three rows by that side's class (`OwnedCasesIn`, `OwnedFieldsOut`, `OwnedCasesOut`); **shared** sides are one repeated row variable.
- **One side shared, one owned, decided by the input:** record input shared / output owned; variant input owned / output shared (see the four-cell table in `Data.Profunctor.Row`).
- **A block is its shape's merge**, with nothing added: `AllOf.do` = `recordToRecord`, `AnyOf.do` = `recordToVariant`, `OneOf.do` = `variantToVariant`, `EachOf.do` = `variantToRecord`. A block MUST NOT be a second primitive.
- **Tensor law** (stated in `Data.Profunctor.Row`, *The tensor law*): a record-fed merge has its strength's type with the bystander in second place (the tensor); a variant-fed merge is the copairing. A new merge MUST be stated in one of those forms and name the side it shares and the free map that pays for it.
- **Strength and merge:** on diagonals the merge has `Category` for superclass and the wire is the merge's residual operand. `PUI` instantiates neither `Strong` nor `Choice`; strengths are written over the merge. **Checkable form:** `grep -rEn "^import Data\.Profunctor\.(Strong|Choice)\b" src/ demo/ extras/*/Data/Profunctor/` is empty; `profunctor-lenses` is in no dependency list.
- Merge emissions MUST be runtime-exact: trimmed to their declared row before the gates combine them.

### L5. Units are forced, not designed.
- Every shape's unit MUST own nothing and MUST be named beside its residual operand. `merge f unit ≈ f` at every shape (test/Exhaustive.purs); a merge MUST NOT carry a second unit.
- Owned sides stay empty; a record gate MUST treat zero-field contributions as no contribution, making the `}{` unit inert.
- Pointing is `announce`, never a unit's. Every starvation bug in the library's history was variant behaviour where record behaviour was required; units and point make that a diagnosable error.

### L6. Record gates.
- A gate MUST withhold until every field has a producer that has spoken, and retain last-known values thereafter. **Zero-field operands are pre-satisfied and inert**, so a wire, a silent display and an announcing one are one operand.
- A step MUST release when every participant answered in it, or when it restated the participants, and otherwise release nothing and keep what it learnt. One gating rule, written where it runs — no second statement.
- A gate MUST NOT be papered over with invented data. *Rejected:* type-derived seeds (`Initial`/`Default`), auto-announcing leaves, `Maybe initial` slots in wiring. Any proposal whose effect is "gates open at registration" is wrong by construction.

### L7. Pointedness is a typing discipline, supplied by terms.
- Every vocabulary's `body` demands `PUI Web {} []`, feeds `{}` once after registration, and listens with `case_`. The one exit is `closed`; an app left open fails at `body`.
- The knot MUST be primed by a term the caller supplies (`# looped # with seed`, or `feeds @l` above it). An unprimed knot is a compile error at `body` naming the fields.
- Cues (`PUI Web [] {}`) are never fed; the host MUST NOT feed a mounted component. `body app = mounted (begun >>> app)`. A seed is no point.
- At most **one knot** per app. The occurrence path MUST be written as one line, `( emitters; dialogs; handlers; conclusions ) # stepped`. No `looped` inside another; `feeds @l` stands above the knot, never inside.
- **What becomes known is decided in `][` alone:** `}[` and `]{` leaves MUST NOT take a function that decides what becomes known. **Every handler is an action.** An edit with consequences is `edits @l`, never a function mapped over an editor's line. An emitter MUST NOT be primed.

### L8. Values on the wire are plain business values.
- No metadata, transiency flags, dirty bits or wrapper types on emissions. Temporal semantics MUST be derived from time (quiescence, registration moment). *Rejected:* the `New` continuity-Boolean wrapper.

### L9. Identity is data; reconciliation is naturality.
- Collection identity MUST be materialized as a field `@l` of the element row, never a DOM annotation, render index or anything read back from what an element shows.
- Identity is unforgeable where the carrier owns it: in `acted` the element is typed at its whole row, key included, and the carrier re-sets the key on every emission.

### L10. Direct wiring. No virtual DOM, ever.
- No diffing trees, no re-rendering to reconcile, no runtime reconstruction of a correspondence the program wrote down. A feed updates exactly what the wiring reaches; code order is DOM order.
- Fixed structure is fed as data through retaining collection members; wholesale rebuild (`dynamic`, `each`) only where structure genuinely varies.
- No markup DSL, no template language, no HTML string surface in the public vocabulary.

### L11. No global anything.
- No global store, dispatcher, message bus, subscription registry, context providers, portals or ref escape hatches. All communication travels the wires: composition, merges, the one knot.
- A vocabulary MUST NOT act on the page at import time; page-level setup is the work of its `body`, run at mount.

### L12. The vocabulary never forces a nominal type.
- Rows speak business labels; options are anonymous records; durations are `{ ms :: Number }`, never `Milliseconds`; selector options carry variant-row values, never strings as enums. *Rejected:* `labeled`.

### L13. Laws before API; failures have names.
- A combinator without laws in its module header is not vocabulary. The six shape laws sit in `Data.Profunctor.Row` (*The laws*); value-level laws run in `spago test`, carrier-only laws in the smoke harness.
- A law of the algebra MUST be read off the row shapes; what a vocabulary's leaves promise beyond that is **leaf protocol**, checked as such (leaf-law bench, test/Exhaustive.purs).
- Wrong programs MUST fail with names: compile errors where types can carry the judgment, named runtime watchdogs where they cannot.
- **No silent information loss.** A combinator MUST NOT discard emissions unless they have nowhere to go. `npm run check-view-model` rejects editor words inside `actedOf` elements. No counit; `closed` is the one exit.

### L14. The library stays small by rule, not by accident.
- **Demo-reachability:** every export is reached by a demo or a law test; what nothing reaches gets pruned.
- **Three grounds delete a word:** subsumption (*e.g.* `synced`/`latch` → `looped`, `Sequencing` → `Acting`, `labeled`, `constantly`, `humanizeLabel`, the per-shape knots); narrowing/widening coercions (inlined, never vocabulary); unreachable by design (a word whose only use another rule forbids).
- **What the app needs to hold is a state field; occurrences are handled in the app's loop.** A word MUST NOT keep application state the state row does not hold, nor fold occurrences beside the loop's handlers.
- **The environment is never a source.** Facts of the host are read beside the state (`reading @l`, `stamping @l`, `stampingEdits @l`); `PUI.Web` names each fact once per form. *Rejected:* `clock @l`.
- **Scope:** bambik owns state↔UI wiring and its algebra. No router, animation system, theme engine, CSS-in-PS layer, state-management add-on, HTTP client.

### L15. Demos are the contract.
- `demo/7guis/`, `demo/nguis/` are the compatibility fixtures. Any library change MUST leave every demo compiling, bundling and behaving correctly, verified by:
  1. `spago build`
  2. `spago test`
  3. `npm run bundle-demos`
  4. `npm run smoke`
  All four green is the precondition for merging.
- A demo may change only when the demo is the subject. A library change that forces demo edits is an **API break**: deliberate, documented, applied across all demos and docs in the same change.
- Coverage grows with the vocabulary and never shrinks: every new word lands with a demo and a law test or bench row.

### L16. The import tower.
Three floors, each greppable:
- **Algebra layer** (`PUI`, `Data.Profunctor.Row.*`, `Data.Profunctor.Keyed.*`, coined classes) — the only importer of `Data.Profunctor` and its `.Costrong`/`.Cochoice` siblings; never `.Strong`/`.Choice`.
- **Vocabulary layer** (`PUI.Web.*`, packaged controls) — builds from the carrier plus the row vocabulary, never imports the ecosystem algebra. **Checkable form:** `grep "import Data.Profunctor (" src/PUI/Web/ demo/` is empty.
- **Application layer** — vocabulary only, no `Data.Profunctor`, no carrier internals.

**Mechanism-argument doctrine:** a projection is an argument of the mechanism that consumes it, never a loose `lcmap`/`rmap`. A shape none fits is a missing-vocabulary signal, never a reason to import one floor down.

### L17. Copy is a function, not a field.
- A display whose content is copy MUST take a read function (`text :: ({|r} -> String) -> PUI Web {|r} {|r}`) and carry no label. The function MUST be a named function of the business module. A field shown as stored uses `textAt @l`. No formatter brackets, no view-side lambdas, no read adopter.
- Numeric displays (`linearProgress`, `progressBar`, `gauge`, `ratingDisplay`) take a read function too — derivation is formatting — and only that. Quantity editors keep label-as-field.
- A state field MUST exist because the app must hold it, not because a display wanted a `String`. A `present<App>` normalization feeding a display is a violation. A shared read is `derived (derivation @l f)`, not a field. **Checkable form:** `npm run check-view-model` rejects any lambda in a `text` read.
- A status tells its case (`snackbar @"Card charged"`). Its primed sibling tells a line of what is known (`snackbar' @l line`) — copy is the one function a `]{` leaf may take.

### L18. A view determines its business module's interface up to the tails.
- **A business function is typed at its line's row — no `Union`.** Read functions, handlers, classifiers, normalizers, actions' `Aff` all take the row the line is fed. An open-row footprint narrowed by hand from a hint was tried and withdrawn.
- **No `Eq`/`Ord` a business type must close.** Options and keys compared structurally via `Data.Profunctor.Keyed.Structural` through `Foreign`. An exported signature MUST NOT carry a constraint only a concrete row can discharge. *Rejected:* `listOf` once passed `Union r () r` to every caller.
- **Splits at labels the view names.** `looped` re-feeds the whole row; a sub-record is focused by the field that holds it.
- **A field is named, never picked.** A line reading one stored field MUST name it by label in the reading word's own slot; `npm run check-view-model` rejects `_.l`. Every function-taking reader has a label sibling (`textAt @l`, `providedAt @c @l`, …).
- **The view determines the interface up to its tails.** A view compiled with a typed hole in place of every imported value MUST report each hole at the type the view gives it, with tails (what only business functions reach) left unknown. A word MUST NOT take, as a visible type argument, a row its function or value argument brings.
- **Checkable form:** `npm run check-determined` compiles every demo's view with typed holes and checks each exported signature is its hint's instance. No runtime hole (removed with its sweep).

### L19. What is drawn leads; what is wired trails.
- Every view line is `uiElement # plumbing` (writing.md, *Formatting*). The API is shaped by the line.
- A word that **draws nothing** (pane, collection, `stepped`, `looped`, `with`, `edits`, `action`, `joined`, `introduced`, `supplied`, `continued`, `acknowledged`) takes the component it wraps as the last argument and is written trailing. It MUST NOT be published in a form that can only lead.
- A word that **draws** (ocular, framing component, `body`) leads with `$`. A decorator rides its element and never leads. Exception: `static (…)`.
- When a behaviour cannot be written trailing, the fix is in the leaves. *Rejected:* `prefixed`/`suffixed`.

### L20. Design systems are interchangeable.
- One business module runs under every vocabulary (`HTML`, `MDC2`, `MDC3`, `Shoelace`, `Fluent`, `Bootstrap`); a twin is view-only diff. Shared concepts get the **same name and the same signature** across vocabularies.
- Catalogue differences appear under the catalogue's own names, never papered over; gaps stay gaps. A twin MUST NOT build a missing leaf from a bare element.
- Every vocabulary keeps leaf protocols identical and enters through its own `body` (or `mounted`) doing that catalogue's page setup.
- **Checkable form:** twins share their business module verbatim; the leaf-law bench checks each vocabulary's leaves on the real DOM.

### Admission gates

Any proposed change passes these in order:
1. **Derivation** — locate it in the algebra; if a new concept, prove irreducibility.
2. **Laws** — stated in the module header before any demo; value-level tests on the probe carrier, bench or smoke for carrier-only.
3. **Subsumption sweep** — ask what the new form makes derivable, and delete that.
4. **Honesty audit** — no dishonest instance, no unjustified default, no wire metadata, no renaming of ecosystem concepts.
5. **Reachability** — a demo or law test reaches it; exactly one nominal type (`Expr`) survives in demos.
6. **Green stack** — L15's four commands pass; no demo edited except where the demo is the subject.
7. **Sync** — library rules here; application rules only in `.claude/skills/developing-bambik-apps/writing.md`. Deployed restatements are exactly two: the demo pages' code-style note and `demo/workflow.html`.

## Working in this repo

- Setup: `npm install`, `export PATH=$PWD/node_modules/.bin:$PATH`, `spago build`. `purs --version` must report `0.15.16 [development build ...]`.
- Keep `spago build -w` running in the background and read its output after each edit. It covers the library, the tests and the demos. It exits when stdin closes, so never redirect from `/dev/null`.
- Run only one watcher per `output/`. Parallel agents use `flock <lockfile> spago build` or git worktrees.
- `npm run dev [name|app|set …]` serves the demos at `http://127.0.0.1:1234/`.

## Verification

Before anything merges, all four L15 commands must pass in full: `spago build`, `spago test`, `npm run bundle-demos`, `npm run smoke`. Each tool's manual is its header:

| Command | Manual |
| --- | --- |
| `spago test` | test/Main.purs, test/Exhaustive.purs |
| `npm run smoke` | scripts/smoke/run.mjs (bundle the demos first) |
| `npm run part -- <app> [Part]` | scripts/part-test.mjs |
| `npm run check-view-model` | scripts/check-view-model.mjs |
| `npm run check-determined` | scripts/check-determined.mjs (guardrail L18) |
| `npm run bench` | scripts/bench/run.mjs, doc/benchmark-plan.md (about 30 min; not part of L15) |

## Deploying demos

1. `npm run bundle-demos` (scripts/bundle.mjs).
2. `npm run deploy-demos` copies the demo tree to host `xyz` (root@erykciepiela.xyz, see `~/.ssh/config`) at `/var/www/html/bambik/demo/`. It deletes nothing, so a removed or renamed directory stays on the host until you remove it by hand. `npm run deploy-diner` publishes Diner on its own at `/var/www/html/diner/`.
3. Check that `http://erykciepiela.xyz/bambik/demo/<d>/` (or `/diner/`) returns 200 over plain HTTP.

## Cutting a release

1. Before tagging, update the tag in the dependency table of `.claude/skills/developing-bambik-apps/bootstrap.md`, so the tagged tree names its own tag. The same file names the variant fork's tag twice (the table and the `packages.dhall` template); both must equal the one in this repo's `packages.dhall`. Nothing else in the scaffold carries a version.
2. Run the full L15 check, tag the verified commit (`git tag -a vX.Y.Z`), and push the tag and the branch.
3. Build the skill archive from the tagged tree, so it matches the tag exactly, and create the release with it attached. The skill folder holds `SKILL.md` and the three procedure documents it links to (`bootstrap.md`, `writing.md`, `building.md`), so the archive is the folder as tagged. `gh` is logged in through `gh auth login`, its token in the system keyring; `GITHUB_TOKEN` must not be set, since `gh` prefers it to the keyring. By decision, the body contains only the skill-usage prompt with this tag's asset URL, in `body.md`:

```sh
mkdir -p /tmp/skillpack && cd /tmp/skillpack
git -C <repo> archive vX.Y.Z .claude/skills/developing-bambik-apps | tar x --strip-components=2
tar czf developing-bambik-apps-vX.Y.Z.tar.gz developing-bambik-apps
gh release create vX.Y.Z developing-bambik-apps-vX.Y.Z.tar.gz --repo restaumatic/bambik \
  --verify-tag --title "bambik vX.Y.Z" --notes-file body.md
```

4. To verify, `gh release view vX.Y.Z --repo restaumatic/bambik --json isDraft,assets` must show the asset's `state` as `uploaded` and `isDraft` false. Then download the new asset and unpack it with README's install command into a throwaway directory.
