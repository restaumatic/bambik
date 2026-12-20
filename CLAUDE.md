# Bambik

This is a research project exploring the idea of *profunctor user interfaces*: web UIs written in [PureScript](https://www.purescript.org/), built over a design system (Material Design 2 and 3, Shoelace, Fluent, Bootstrap, or plain HTML) where UI is a row profunctor.

This file is a map, plus the library's normative rules (*Guardrails*). The map says where each topic is stated once; the *Guardrails* section is itself that one place for MUST / MUST NOT rules and admission gates. Working in this repo, verification, deploy and release follow — each stated once, here.

## Where things are stated

| Topic | Document |
| --- | --- |
| The idea | `README.md` (the entry); `Data.Profunctor.Row`'s header (the algebra in brief); the demos in the order of demo/index.html's *Start here* (the idea in practice). |
| Archive | `doc/presentation-20min.md` — an older talk, kept for archival reasons; it predates the current `PUI` and the present vocabularies. |
| Library rules (MUST / MUST NOT) and the admission gates for any new combinator, class, component or demo idiom | Below, under *Guardrails* (L1–L20). A change that breaks a rule is wrong even if it works. **L15** (the demos are the compatibility contract) and **L16** (the import tower) apply to every change. |
| How application code is written, demos included: terms, the four shapes and the rows of the app's cycle, the pipeline, app shape, code style | .claude/skills/developing-bambik-apps/writing.md. Read it before writing or reviewing a demo. Its deployed copies are demo/index.html's `#code-style` and `#tracing` notes, and demo/workflow.html, a replay of its *Writing order*; update them when writing.md changes. |
| What each word does, its signature and its laws | the module headers (`npm run api-docs` renders them into `generated-docs/md/`) |
| The algebra: shapes, merges, units, strengths, laws | `Data.Profunctor.Row`'s header; extras/*/README.md for each package |
| `PUI`'s contract | its header, src/PUI.purs |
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
| Terms | the module header at each term's layer; the index is below, *Terms* |
| History | the git log, and up to 2026-11-19 `git show 14be75ce:CHANGELOG.md`. Notes on removed features go only in commit messages. |

## Source map

- **extras/row-profunctor/Data/Profunctor/Row.purs**: the algebra in brief — the four shapes, their merges, units and strengths, and the six laws; **Row/{RecordToRecord,RecordToVariant,VariantToVariant,VariantToRecord}.purs**: one shape each, its class, merge and unit.
- **extras/keyed-profunctor/Data/Profunctor/Keyed.purs**: the keyed square's floor — the four shapes over a runtime key, for collections; **Keyed/{Acting,Gathering,Dispatching,Accumulating}.purs**: one shape each (`}{`, `}[`, `][`, `]{`); **Keyed/Structural.purs**: structural equality and order of plain values, so no business type need close `Eq`/`Ord`.
- **extras/profunctor/Data/Profunctor/{Resolving,Retaining}.purs**: the coined strengths at `}[` and `]{`, stated positionally beside `Strong` and `Choice`; **{Coresolving,Coretaining}.purs**: their co-strengths.
- **extras/variant/Data/Variant/Case.purs**: the case label of a variant value, read at runtime.
- Each extras package but variant has a README.md.
- **src/PUI.purs**: `PUI`, the loop `looped`, the host-neutral vocabulary, and the plumbing the vocabularies build on (its export list keeps them apart).
- **src/PUI/Web.purs** (+ .js): `PUI Web` and the element-neutral web vocabulary.
- **src/PUI/Web/HTML.purs**, **SVG.purs**: the plain-HTML floor and SVG.
- **src/PUI/Web/{MDC2,MDC3,Shoelace,Fluent,Bootstrap}.purs** (+ .js): the design-system vocabularies.
- **test/**: Main.purs (the laws), Exhaustive.purs (bounded exhaustive check of the merges), Observing.purs (probe handles).
- **demo/7guis/**, **demo/nguis/**: the demo suites. **demo/diner/**: Diner, the example of a larger application — where each 7GUIs and nGUIs demo is one small task.
- **demo/laws/**: the leaf-law benches.
- **scripts/**: the demo registry, bundler, dev server, checks, smoke tests, part tests and benchmark.

## Reading order

**For a new contributor reading the library front-to-back:**

1. `README.md` — entry and pitch.
2. `doc/variant-sugar.md`, then *Terms* below — the notation, and where each term the files that follow use is defined.
3. `extras/row-profunctor/Data/Profunctor/Row.purs` header — the algebra in brief.
4. `src/PUI.purs` header — `PUI`.
5. `src/PUI/Web.purs` header — `PUI Web`.
6. One design-system vocabulary header (e.g. `src/PUI/Web/MDC3.purs`) — to see the shape.
7. `extras/*/README.md`, in order: `row-profunctor` → `keyed-profunctor` → `profunctor`. The first two follow directly from step 3; `profunctor` holds the coined classes the Guardrails cite.
8. `test/Main.purs` header + `test/Exhaustive.purs` header — together list the laws these two files check (`Main.purs` case by case; `Exhaustive.purs` the merge laws under a bound). The rest of both files is `PureScript` test code, executed by `spago test`, not read.
9. Demos in the order of demo/index.html's *Start here* — the contract made executable.
10. Return to this document, now for *Guardrails* (L1–L20), *Working in this repo*, *Verification*, *Deploying demos*, *Cutting a release* — the map, Source map and Reading order were already read when you arrived.

Script headers (listed under *Verification*) and `demo/page.js` are tool manuals: looked up when the tool is run, not read front-to-back. The snapshot documents under `doc/` (`7guis-comparison.md`, `benchmark-plan.md`, `presentation-20min.md`) are optional one-time reads on no critical path.

**For an agent changing a file:** this document is auto-loaded and carries the *Guardrails*. Then read the module header being edited (PUI / Web / vocabulary / Row / extras) and the demos reaching the surface (the **L15** contract). Fetch `doc/variant-sugar.md` or a tool-script header only if the change calls for it.

## Terms

Every term is defined once, in the header of the module at its layer (L3's table names the layers); this section only says where. Terms known from PureScript or the profunctor ecosystem are not restated, nor are code names (`Registration`, `Feed`, `Emit`, `Step`, `Answer`, `looped`, `identity`, `Ocular`, `Decoration`, `cue`, `probe`, …): their doc comments define them.

| Terms | Defined in |
| --- | --- |
| record, variant, label, shape, diagonal/mixed, component, merge, operand, shared/owned, unit, residual operand, strength, pass/refine/replace, script, step, `≈`/`⊑` | `Data.Profunctor.Row`'s header |
| narration, interaction, transaction, conclusion (the arrows), state, seed, pane, leaf, leaf protocol, arming, gate | `PUI`'s header |
| element, a label as the copy it draws, editor, display, status, design system, catalogue, vocabulary, twin | `PUI.Web`'s header |
| known/told/asked/done and their plain words (the row a line is fed, emitted case, outcome), read function, transaction function, case function, business module, tails | .claude/skills/developing-bambik-apps/writing.md, *Terms* |

## Guardrails

Normative. Every MUST / MUST NOT is strict: a change that violates one is wrong even if it works. Groundings sit in file headers; precedents name the rejected design, not the date. The git log is the full record.

> A UI component is a profunctor. Everything is structure on the one core type — instances, plain combinators, laws — never machinery beside it.

### L1. One core type.
- Core: `newtype PUI m i o = PUI (m (Registration i o))`, spelled out by the type synonyms `Registration`, `Feed`, `Emit`, `Step`, `Answer` — each defined and documented in `src/PUI.purs`.
- A feed or emission is one synchronous step; its answer completes when the runs it started are over. A component MUST NOT learn a run is over from anything but that answer.
- A component passing a feed or emission on MUST pass the answer back. The registration is the only form: continuation and leg carry the answer.
- Every feature MUST be an instance of a class on `PUI m`, a plain combinator over such, or a law relating them. No runtime beside the type (no scheduler, store, context registry, lifecycle machine).
- Before a bespoke class or combinator is admitted, it MUST be located in standard algebra first; a new concept needs proof of irreducibility. *Rejected:* `Sequencing` (now `Acting`), `synced`/`latch` (now `looped`). *Model proofs:* `looped`, `Resolving`, `Retaining`.

### L2. Polymorphism in `p`, honest instances.
- `Data.Profunctor.*` MUST stay generic in `p`; laws MUST be testable on `PUI Effect` without a DOM.
- A class MUST NOT be given an instance a `p` cannot honestly support. Missing instances are theorems about that `p` (`(->)` has no `Retaining`, no `Resolving`, no `announce` or `looped`) and MUST be kept missing.

### L3. The compass is closed: four shapes, and only four.
- Rows come in two shapes, record `{ … }` and variant `[ … ]`, giving four component shapes: `}{`, `}[`, `][`, `]{`. No fifth.
- Every exported component MUST end in one of the four row forms, each side a record or a variant. The sort of each shape and its words sit in `Data.Profunctor.Row`'s header; update it when the table shifts.
- **An ocular is typed at rows** (`Ocular`, `RowShaped`); ocular admission law: `ocular (merge w v) = merge (ocular w) v`. A wrapper at any type is a `Decoration`, exported as such and never as an ocular: an element's attributes and classes (`cl`, `attr`, `attrDyn`, `init`, `el`, …), and `separating` and `revealing`. `Ocular` is the one ocular type: a container restricted to one shape, or a collection's container (rows or arrays of rows, `Collected`), states that in its own signature, never through a named sub-type.
- In `PUI` the four shapes are the four arrows of the cycle `looped` closes — narration, interaction, transaction, conclusion (`PUI`'s header); the application names the rows between them known/told/asked/done (writing.md, *Terms*). Docs MUST use these words.
- **Docs speak their layer's words**, each defined where *Terms* says: prose says the state and the business module, and MUST NOT say *model*, *view model* or *event* (a DOM event stays a DOM event); identifiers keep their names. Below the web vocabularies (algebra, `PUI`) prose MUST NOT use visual words (view, screen, render, display) or cite leaves, and no layer explains its own words with a higher layer's (the row words known/told/asked/done are the application's). A code name is no vocabulary word: its doc comment defines it, and no glossary restates it.

  | Layer | Its words (each layer also uses those below it) |
  | --- | --- |
  | Algebra (`extras/`) | record, variant, label, shape, diagonal/mixed, component, merge, operand, shared/owned, unit, residual operand, strength, pass/refine/replace, script, step, `≈`/`⊑` |
  | `PUI` | narration/interaction/transaction/conclusion, state, seed, pane, leaf, leaf protocol, arming, gate |
  | Web vocabularies | element, a label as the copy it draws, the kinds of leaf (editor, display, status), design system, catalogue, vocabulary, twin |
  | Application (writing.md, *Terms*) | known/told/asked/done and their plain words, read function, transaction function, case function, business module, tails |
- **Diagonals are monotone in definiteness:** a line passes the row or makes it more definite; it MUST NOT lower definiteness. A merge is the other operation. Every diagonal word is in one of three cells per shape — pass, refine, replace — and a new one MUST name its cell.
- Every component is one shape; rows MUST speak the **label** (the leaf's own type argument). No canonical label (`value`/`clicked`/`event`) in application code. A leaf reading structured data takes a read function; it MUST NOT force the app to name rows by the leaf's private names. No rename adopter (*rejected:* `asField`/`asCase`).
- **Conditions are cases.** No published word may need the app to store a `Maybe`, or a `Boolean` no Boolean editor edits. `Boolean` enters a row only through `checkbox`, `toggleSwitch`, `iconToggle`. *Rejected:* `optioned`.
- **A label is the copy it draws.** Interactions take no `label:` config (two buttons = two cases). Editors take no caption; copy variants ride the primed sibling. A leaf takes no options record unless genuinely needed; optional presentation is a primed sibling. Selector options MUST render in the order written.
- **Anchor invariant:** every view line names exactly one semantic anchor in the anchor's own position. A visible `@"…"` names a row label; copy that is no label is a String value (`staticText`, `topAppBar`, `columnHeader`). An ocular MUST NOT take a label.
- `group @l` is a component, not an ocular. The blind `card` stays only for surfaces that edit nothing; around editors or the whole app it is wrong. **Checkable form:** `grep "focusField\|focusCase" demo/` is empty.

### L4. The merge law.
- One form: every merge takes two operands. **Owned** sides relate three rows by that side's class (`OwnedCasesIn`, `OwnedFieldsOut`, `OwnedCasesOut`); **shared** sides are one repeated row variable.
- **One side shared, one owned, decided by the input:** record input shared / output owned; variant input owned / output shared (see the four-cell table in `Data.Profunctor.Row`).
- **A `do` block is its shape's merge**, with nothing added: `AllOf.do` = `recordToRecord`, `AnyOf.do` = `recordToVariant`, `OneOf.do` = `variantToVariant`, `EachOf.do` = `variantToRecord`. A `do` block MUST NOT be a second primitive.
- **Tensor law** (stated in `Data.Profunctor.Row`, *The tensor law*): a record-fed merge has its strength's type with the carried `c` in second place (the tensor); a variant-fed merge is the copairing. A new merge MUST be stated in one of those forms and name the side it shares and the free map that pays for it.
- **Strength and merge:** on diagonals the merge has `Category` for superclass and `identity` is the merge's residual operand. `PUI` instantiates neither `Strong` nor `Choice`; strengths are written over the merge. **Checkable form:** `grep -rEn "^import Data\.Profunctor\.(Strong|Choice)\b" src/ demo/ extras/*/Data/Profunctor/` is empty; `profunctor-lenses` is in no dependency list.
- Merge emissions MUST be runtime-exact: trimmed to their declared row before the gates combine them.

### L5. Units are forced, not designed.
- Every shape's unit MUST own nothing and MUST be named beside its residual operand. `merge f unit ≈ f` at every shape (test/Exhaustive.purs); a merge MUST NOT carry a second unit.
- Owned sides stay empty; a record gate MUST treat zero-field contributions as no contribution, making the `}{` unit inert.
- Only `announce` emits at registration; no unit does. Every starvation bug in the library's history was variant behaviour where record behaviour was required; units and `announce` make that a diagnosable error.

### L6. Record gates.
- A gate MUST withhold until every field has a producer that has spoken, and retain last-known values thereafter. **Zero-field operands are pre-satisfied and inert**, so `identity`, a silent display and an announcing one are one operand.
- A step MUST emit when every merge operand answered in it, or when it restated the merge operands, and otherwise emit nothing and keep what it learnt. One gating rule, written where it runs — no second statement.
- A gate MUST NOT be papered over with invented data. *Rejected:* type-derived seeds (`Initial`/`Default`), auto-announcing leaves, `Maybe initial` slots in wiring. Any proposal whose effect is "gates open at registration" is wrong by construction.

### L7. A start is a typing discipline, supplied by terms.
- Every vocabulary's `body` demands `PUI Web {} []`, feeds `{}` once after registration, and listens with `case_`. The one exit is `closed`; an app left open fails at `body`.
- `looped` MUST be primed by a term the caller supplies (`# looped # with <seed>`, or `feeds @l` above it). An unprimed `looped` is a compile error at `body` naming the fields.
- Cues (`PUI Web [] {}`) are never fed; the host MUST NOT feed a mounted component. `body app = mounted (begun >>> app)`. A seed is no `announce`.
- At most **one `looped`** per app. Interactions, transactions (dialogs, then actions) and conclusions MUST be written as one line, `( … ) # stepped`, in that order. No `looped` inside another; `feeds @l` stands above `looped`, never inside.
- **What becomes known is decided in `][` alone:** `}[` and `]{` leaves MUST NOT take a function that decides what becomes known. **Every transaction on the `stepped` line is an action or a dialog.** An edit with consequences is `edits @l`, never a function mapped over an editor's line. An interaction MUST NOT be primed.

### L8. Values on the wire are plain business values.
- No metadata, transiency flags, dirty bits or wrapper types on emissions. Temporal semantics MUST be derived from time (quiescence, registration moment). *Rejected:* the `New` continuity-Boolean wrapper.

### L9. Identity is data; reconciliation is naturality.
- Collection identity MUST be materialized as a field `@l` of the item row, never a DOM annotation, render index or anything read back from what an element shows.
- Identity is unforgeable where `PUI` owns it: in `acted` the item is typed at its whole row, key included, and `PUI` re-sets the key on every emission.

### L10. Direct wiring. No virtual DOM, ever.
- No diffing trees, no re-rendering to reconcile, no runtime reconstruction of a correspondence the program wrote down. A feed updates exactly what the wiring reaches; code order is DOM order.
- Fixed structure is fed as data through retaining collection members; wholesale rebuild (`dynamic`, `each`) only where structure genuinely varies.
- No markup DSL, no template language, no HTML string surface in the public vocabulary.

### L11. No global anything.
- No global store, dispatcher, message bus, subscription registry, context providers, portals or ref escape hatches. All communication travels the wires: composition, merges, the one `looped`.
- A vocabulary MUST NOT act on the page at import time; page-level setup is the work of its `body`, run at mount.

### L12. The vocabulary never forces a nominal type.
- Rows speak labels; options are anonymous records; durations are `{ ms :: Number }`, never `Milliseconds`; selector options carry variant-row values, never strings as enums. *Rejected:* `labeled`.

### L13. Laws before API; failures have names.
- A combinator without laws in its module header is not vocabulary. The six shape laws sit in `Data.Profunctor.Row` (*The laws*); value-level laws run in `spago test`, laws only `PUI Web` can show in the smoke harness.
- A law of the algebra MUST be read off the row shapes; what a vocabulary's leaves promise beyond that is leaf protocol, checked as such (leaf-law bench, test/Exhaustive.purs).
- Wrong programs MUST fail with names: compile errors where types can carry the judgment, named runtime watchdogs where they cannot.
- **No silent information loss.** A combinator MUST NOT discard emissions unless they have nowhere to go. `npm run check-view-model` rejects editor words inside `actedOf` items. No counit; `closed` is the one exit.

### L14. The library stays small by rule, not by accident.
- **Demo-reachability:** every export is reached by a demo or a law test; what nothing reaches gets pruned.
- **Three grounds delete a word:** subsumption (*e.g.* `synced`/`latch` → `looped`, `Sequencing` → `Acting`, `labeled`, `constantly`, `humanizeLabel`, the per-shape forms of `looped`); narrowing/widening coercions (inlined, never vocabulary); unreachable by design (a word whose only use another rule forbids).
- **What the app needs to hold is a state field; emitted cases are handled in the app's loop.** A word MUST NOT keep application state the state row does not hold, nor fold emitted cases beside the loop's transactions.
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
- **Vocabulary layer** (`PUI.Web.*`, packaged components) — builds from `PUI` plus the row vocabulary, never imports the ecosystem algebra. **Checkable form:** `grep "import Data.Profunctor (" src/PUI/Web/ demo/` is empty.
- **Application layer** — vocabulary only, no `Data.Profunctor`, no `PUI` internals.

**Mechanism-argument doctrine:** a projection is an argument of the mechanism that consumes it, never a loose `lcmap`/`rmap`. A shape none fits is a missing-vocabulary signal, never a reason to import one floor down.

### L17. Copy is a function, not a field.
- A display whose content is copy MUST take a read function (`text :: ({|r} -> String) -> PUI Web {|r} {|r}`) and carry no label. The function MUST be a named function of the business module. A field shown as stored uses `textAt @l`. No formatter brackets, no view-side lambdas, no read adopter.
- Numeric displays (`linearProgress`, `progressBar`, `gauge`, `ratingDisplay`) take a read function too — derivation is formatting — and only that. Quantity editors keep label-as-field.
- A state field MUST exist because the app must hold it, not because a display wanted a `String`. A `present<App>` normalization feeding a display is a violation. A shared read is `derived (derivation @l f)`, not a field. **Checkable form:** `npm run check-view-model` rejects any lambda in a `text` read.
- A status tells its case (`snackbar @"Card charged"`). Its primed sibling tells a line of what is known (`snackbar' @l line`) — copy is the one function a `]{` leaf may take.

### L18. A view determines its business module's interface up to the tails.
- **A business function is typed at its line's row — no `Union`.** Read functions, transaction functions, case functions, normalizers, actions' `Aff` all take the row the line is fed. An open-row footprint narrowed by hand from a hint was tried and withdrawn.
- **No `Eq`/`Ord` a business type must close.** Options and keys compared structurally via `Data.Profunctor.Keyed.Structural` through `Foreign`. An exported signature MUST NOT carry a constraint only a concrete row can discharge. *Rejected:* `listOf` once passed `Union r () r` to every caller.
- **Splits at labels the view names.** `looped` re-feeds the whole row; a sub-record is focused by the field that holds it.
- **A field is named, never picked.** A line reading one stored field MUST name it by label in the reading word's own slot; `npm run check-view-model` rejects `_.l`. Every function-taking reader has a label sibling (`textAt @l`, `providedAt @c @l`, …).
- **The view determines the interface up to its tails.** A view compiled with a typed hole in place of every imported value MUST report each hole at the type the view gives it, with tails (what only business functions reach) left unknown. A word MUST NOT take, as a visible type argument, a row its function or value argument brings.
- **Checkable form:** `npm run check-determined` compiles every demo's view with typed holes and checks each exported signature is its hint's instance. No runtime hole (removed with its sweep).

### L19. What is drawn leads; what is wired trails.
- Every view line is what it draws, leading, then a `#` chain of words that draw nothing (writing.md, *Formatting*: `$` leads, `#` trails). The API is shaped by the line.
- A word that **draws nothing** (pane, collection, `stepped`, `looped`, `with`, `edits`, `action`, `joined`, `introduced`, `supplied`, `continued`, `acknowledged`) takes the component it wraps as the last argument and is written trailing. It MUST NOT be published in a form that can only lead.
- A word that **draws** (ocular, framing component, `body`) leads with `$`. A decoration rides its element and never leads. Exception: `static (…)`.
- When a behaviour cannot be written trailing, the fix is in the leaves. *Rejected:* `prefixed`/`suffixed`.

### L20. Design systems are interchangeable.
- One business module runs under every vocabulary (`HTML`, `MDC2`, `MDC3`, `Shoelace`, `Fluent`, `Bootstrap`); a twin is view-only diff. Shared concepts get the **same name and the same signature** across vocabularies.
- Catalogue differences appear under the catalogue's own names, never papered over; gaps stay gaps. A twin MUST NOT build a missing leaf from a bare element.
- Every vocabulary keeps leaf protocols identical and enters through its own `body` (or `mounted`) doing that catalogue's page setup.
- **Checkable form:** twins share their business module verbatim; the leaf-law bench checks each vocabulary's leaves on the real DOM.

### Admission gates

Any proposed change passes these in order:
1. **Derivation** — locate it in the algebra; if a new concept, prove irreducibility.
2. **Laws** — stated in the module header before any demo; value-level tests on `PUI Effect`, bench or smoke for laws only `PUI Web` can show.
3. **Subsumption sweep** — ask what the new form makes derivable, and delete that.
4. **Honesty audit** — no dishonest instance, no unjustified default, no wire metadata, no renaming of ecosystem concepts.
5. **Reachability** — a demo or law test reaches it; exactly one nominal type (`Expr`) survives in demos.
6. **Green stack** — L15's four commands pass; no demo edited except where the demo is the subject.
7. **Sync** — library rules here; application rules only in `.claude/skills/developing-bambik-apps/writing.md`. Deployed restatements are exactly two: demo/index.html's `#code-style` and `#tracing` notes, and demo/workflow.html, a replay of writing.md's *Writing order*.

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
