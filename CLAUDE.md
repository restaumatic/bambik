# Bambik

This is a research project exploring the idea of *profunctor user interfaces*: web UIs written in [PureScript](https://www.purescript.org/), built over a design system (Material Design 2 and 3, Shoelace, Fluent, Bootstrap, or plain HTML) where UI is a row profunctor.

## Source map

Each module documents itself in its header: its words, their signatures and their laws.

- **extras/row-profunctor/Data/Profunctor/Row.purs**: the algebra in brief — the four shapes, their merges, units and strengths, and the six laws; **Row/{RecordToRecord,RecordToVariant,VariantToVariant,VariantToRecord}.purs**: one shape each, its class, merge and unit.
- **extras/keyed-profunctor/Data/Profunctor/Keyed.purs**: the keyed square's floor — the four shapes over a runtime key, for collections; **Keyed/{Acting,Gathering,Dispatching,Accumulating}.purs**: one shape each (`}{`, `}[`, `][`, `]{`); **Keyed/Structural.purs**: structural equality and order of plain values, so no business type need close `Eq`/`Ord`.
- **extras/profunctor/Data/Profunctor/{Resolving,Retaining}.purs**: the coined strengths at `}[` and `]{`, stated positionally beside `Strong` and `Choice`; **{Coresolving,Coretaining}.purs**: their co-strengths. doc/profunctor-upstream-plan.md plans upstreaming the four to `purescript/purescript-profunctor` in one PR.
- **extras/variant/Data/Variant/Case.purs**: the case label of a variant value, read at runtime.
- Each extras package but variant has a README.md.
- **src/PUI.purs**: `PUI`, the loop `looped`, the host-neutral vocabulary, and the plumbing the vocabularies build on (its export list keeps them apart); its header is `PUI`'s contract.
- **src/PUI/Web.purs** (+ .js): `PUI Web` and the element-neutral web vocabulary.
- **src/PUI/Web/HTML.purs**, **SVG.purs**: the plain-HTML floor and SVG.
- **src/PUI/Web/{MDC2,MDC3,Shoelace,Fluent,Bootstrap}.purs** (+ .js): the design-system vocabularies. They share names and signatures (guardrail L20), so one shows the shape of all; each header states its basis, page setup, exclusives and gaps.
- **test/**: Main.purs (the laws, case by case), Exhaustive.purs (the merge laws, checked exhaustively under a bound), Observing.purs (probe handles). The two headers list the laws checked; the rest is test code, run by `spago test`, not read.
- **demo/7guis/**, **demo/nguis/**: the demo suites; doc/7guis-comparison.md measures 7GUIs against other frameworks. **demo/diner/**: Diner, the example of a larger application — where each 7GUIs and nGUIs demo is one small task. It is also the benchmark: doc/benchmark-plan.md and `Diner.Service`'s header.
- **demo/laws/**: the leaf-law benches.
- **demo/index.html**: the demo index; its *Start here* is the reading order through the demos. **demo/page.js**: the demo page chrome, documented in its header.
- **scripts/**: the demo registry, bundler, dev server, checks, smoke tests, part tests and benchmark; each script's header is its manual (see *Verification*). The header of scripts/demos.mjs holds the registry and the naming conventions (one app per directory, twins, module names).
- **.claude/skills/developing-bambik-apps/**: the authoring skill, shipped with each release. **writing.md**: how application code is written, demos included — terms, the four shapes and the rows of the app's cycle, the pipeline, app shape, code style, and tracing and the starvation watchdog (*When it does not propagate*); read it before writing or reviewing a demo; its deployed copies are listed in admission gate 7. **bootstrap.md**: the pins and how an application consumes the library (*Pins*, *Troubleshooting*), the single source of truth for the fork and variant-library versions. **building.md**: dev mode, verification in a headless browser, bundling.
- **doc/**: **variant-sugar.md**, the forked compiler — what it adds and why, the three sugar forms and their desugarings; read it first, since the rest of the repo is written in its notation. The other files are optional: **presentation-20min.md** is an older talk kept for the archive, which predates the current `PUI` and the present vocabularies.

## Guardrails

Normative: a change that breaks a MUST, MUST NOT or MAY is wrong even if it works. *Rejected:* names an excluded design; a rule's reasoning sits in the header of the module it concerns.

> A UI component is a row profunctor. Every feature is structure on the one core type — an instance, a plain combinator or a law — never machinery beside it.

### L1. One core type
- `newtype PUI m i o = PUI (m (Registration i o))`; `Registration`, `Feed`, `Emit`, `Step`, `Answer` are defined in `src/PUI.purs`.
- A feed or emission is one synchronous step. Its answer completes when the runs it started are over; a component MUST NOT learn that any other way.
- A component that passes a feed or emission on MUST pass its answer back. Answers travel only through the registration's continuation and leg.
- Every feature MUST be an instance of a class on `PUI m`, a plain combinator over such instances, or a law relating them. There MUST be no runtime beside the type: no scheduler, store, context registry or lifecycle machine.
- A new class or combinator MUST first be located in standard algebra; a new concept MUST come with a proof of irreducibility. *Model proofs:* `looped`, `Resolving`, `Retaining`.

### L2. Generic in `p`, honest instances
- `Data.Profunctor.*` MUST stay generic in `p`. Its laws MUST be testable on `PUI Effect` without a DOM.
- A class MUST NOT get an instance a `p` cannot honestly support. A missing instance records a fact about that `p` and MUST stay missing: `(->)` has no `Retaining`, `Resolving`, `announce` or `looped`.

### L3. Four component shapes
- A row is a record `{ … }` or a variant `[ … ]`, so a component has one of four shapes: `}{`, `}[`, `][`, `]{`. There MUST be no fifth.
- Every exported component MUST have one of the four shapes. `Data.Profunctor.Row`'s header lists each shape's words and MUST be updated when they change.
- In `PUI` the shapes are the arrows of `looped`'s cycle: narration, interaction, transaction, conclusion. The application calls the rows between them known, told, asked, done. Docs MUST use these words (L22).
- An `Ocular` is a wrapper typed at rows. It MUST satisfy `ocular (merge w v) = merge (ocular w) v` and MUST NOT take a label. An ocular limited to one shape, or a collection's container (`Collected`), says so in its signature, not through a named sub-type.
- A wrapper at any type is a `Decoration` and MUST be exported as one, never as an ocular: element attributes and classes (`cl`, `attr`, `attrDyn`, `init`, `el`, …), `separating`, `revealing`.
- On a diagonal (`}{`, `][`) a line MUST pass its row or make it more definite, never less; the merge (L4) is the only other operation. Every diagonal word is a pass, refine or replace, and a new one MUST name which.
- `group @l` is a component, not an ocular. `card`, which takes no label, MUST wrap only content that edits nothing, never editors or the whole app. **Check:** `grep "focusField\|focusCase" demo/` is empty.

### L4. The merge law
- Every merge MUST take exactly two operands. An **owned** side relates three rows through its class (`OwnedCasesIn`, `OwnedFieldsOut`, `OwnedCasesOut`); a **shared** side is one repeated row variable.
- The input decides which side is shared: a record input is shared, its output owned; a variant input is owned, its output shared.
- A `do` block MUST be exactly its shape's merge, never a second primitive: `AllOf.do` = `recordToRecord`, `AnyOf.do` = `recordToVariant`, `OneOf.do` = `variantToVariant`, `EachOf.do` = `variantToRecord`.
- **Tensor law** (`Data.Profunctor.Row`, *The tensor law*): a record-fed merge has its strength's type with the carried `c` second (the tensor); a variant-fed merge is the copairing. A new merge MUST take one of these forms and name its shared side and the free map that allows the sharing.
- On a diagonal the merge has `Category` as superclass and `identity` as its residual operand. `PUI` MUST NOT instantiate `Strong` or `Choice`; strengths are written over the merge. **Check:** `grep -rEn "^import Data\.Profunctor\.(Strong|Choice)\b" src/ demo/ extras/*/Data/Profunctor/` is empty, and no dependency list names `profunctor-lenses`.
- A merge's emissions MUST be trimmed to their declared row before the gates combine them.

### L5. Units
- Every shape's unit MUST own nothing and MUST be named beside its residual operand. `merge f unit ≈ f` MUST hold at every shape (test/Exhaustive.purs). A merge MUST NOT have a second unit.
- A record gate MUST treat a zero-field contribution as no contribution, which makes the `}{` unit inert.
- Only `announce` emits at registration; a unit MUST NOT.

### L6. Record gates
- A gate MUST withhold until every field's producer has spoken, then retain the last-known values. A zero-field operand is already satisfied and inert, so `identity`, a silent display and an announcing one are the same operand.
- A step MUST emit when every operand of the merge answered in it, or when it restated the merge's operands; otherwise it MUST emit nothing and keep what it learnt. This rule MUST be implemented once, where the gates run.
- A gate MUST NOT be opened with invented data or at registration. *Rejected:* type-derived seeds (`Initial`/`Default`), auto-announcing leaves, `Maybe initial` slots in wiring.

### L7. Starting and closing an app
- Every vocabulary's `body` MUST demand `PUI Web {} []`, feed `{}` once after registration, and listen with `case_`. `closed` is the only exit; an app left open MUST fail at `body`.
- `looped` MUST be primed by a term the caller supplies (`# looped # with <seed>`, or `feeds @l` above it). An unprimed `looped` MUST be a compile error at `body` that names the fields.
- The host MUST NOT feed a mounted component; cues (`PUI Web [] {}`) are never fed: `body app = mounted (begun >>> app)`. A seed is not an `announce`.
- An app MUST have at most one `looped`, never one inside another. `feeds @l` MUST stand above `looped`, never inside it.
- Interactions, transactions (dialogs, then actions) and conclusions MUST be written as one line, in that order: `( … ) # stepped`. Every transaction on that line MUST be an action or a dialog.
- What becomes known MUST be decided only at `][`: `}[` and `]{` leaves MUST NOT take a function that decides it. An edit with consequences MUST be `edits @l`, never a function mapped over an editor's line. An interaction MUST NOT be primed.

### L8. Plain values on the wire
- Emissions MUST be plain business values: no metadata, transiency flags, dirty bits or wrapper types. Temporal meaning MUST be derived from time (quiescence, the registration moment). *Rejected:* `New`, a wrapper carrying a continuity `Boolean`.

### L9. Collection identity
- An item's identity MUST be a field `@l` of its row, never a DOM annotation, a render index or anything read back from an element.
- Where `PUI` owns identity it MUST be unforgeable: in `acted` the item is typed at its whole row, key included, and `PUI` re-sets the key on every emission.

### L10. Direct wiring, no virtual DOM
- There MUST be no tree diffing, no re-rendering to reconcile, and no runtime reconstruction of what the program already states. A feed updates exactly what the wiring reaches; code order is DOM order.
- Fixed structure MUST be fed as data through retaining collection members. Wholesale rebuild (`dynamic`, `each`) is only for structure that varies.
- The public vocabulary MUST NOT offer a markup DSL, a template language or HTML strings.

### L11. No global state
- There MUST be no global store, dispatcher, message bus, subscription registry, context provider, portal or ref escape hatch. All communication travels the wiring: composition, merges, `looped`.
- A vocabulary MUST NOT act on the page at import time; page setup belongs to its `body`, run at mount.

### L12. No forced nominal types
- The vocabulary MUST NOT force a nominal type on the app: rows use labels, options are anonymous records, durations are `{ ms :: Number }` (not `Milliseconds`), and selector options carry variant-row values, not strings as enums. *Rejected:* `labeled`.

### L13. Laws and named failures
- A combinator counts as vocabulary only with its laws in its module header. The six shape laws are in `Data.Profunctor.Row` (*The laws*). Value-level laws run in `spago test`; laws only `PUI Web` can show run in the smoke harness.
- A law of the algebra MUST follow from the row shapes alone. What a vocabulary's leaves promise beyond that is leaf protocol, checked by the leaf-law bench and test/Exhaustive.purs.
- A wrong program MUST fail with a name: a compile error where types can carry the judgment, a named runtime watchdog where they cannot.
- A combinator MUST NOT discard emissions unless they have nowhere to go. There is no counit; `closed` is the only exit (L7). **Check:** `npm run check-view-model` rejects editors inside `actedOf` items.

### L14. Small by rule
- Every export MUST be reached by a demo or a law test; what nothing reaches is removed.
- A word MUST be deleted if another subsumes it, if it is only a narrowing or widening coercion (inline it), or if another rule forbids its only use. *Removed by subsumption:* `synced`/`latch` (→ `looped`), `Sequencing` (→ `Acting`), `constantly`, `humanizeLabel`, the per-shape forms of `looped`.
- What the app must hold MUST be a state field; emitted cases MUST be handled in the app's loop. A word MUST NOT hold application state outside the state row, nor fold emitted cases outside the loop.
- The host environment MUST NOT be a source: facts of the host are read into the row beside the state (`reading @l`, `stamping @l`), and `PUI.Web` names each fact once per form. *Rejected:* `clock @l`.
- Scope is state↔UI wiring and its algebra: no router, animation system, theme engine, CSS-in-PS layer, state-management add-on or HTTP client.

### L15. Demos are the contract
- `demo/7guis/`, `demo/nguis/` and `demo/diner/` are the compatibility fixtures. Every library change MUST leave every demo compiling, bundling and behaving correctly, and MUST pass these before merging:
  1. `spago build`
  2. `spago test`
  3. `npm run bundle-demos`
  4. `npm run smoke`
- A demo MAY change only when it is the subject of the change. A library change that forces demo edits is an **API break**: deliberate, documented, and applied to all demos and docs in one change.
- Coverage MUST NOT shrink: every new word lands with a demo and a law test or bench row.

### L16. The import tower
Three layers, each checkable by grep:
- **Algebra** (`PUI`, `Data.Profunctor.Row.*`, `Data.Profunctor.Keyed.*`, the coined classes): the only layer that imports the module `Data.Profunctor` and its `.Costrong`/`.Cochoice` siblings. It MUST NOT import `.Strong` or `.Choice`.
- **Vocabulary** (`PUI.Web.*`, packaged components): built from `PUI` and the row vocabulary (`Data.Profunctor.Row`, `Data.Profunctor.Keyed.Structural`). It MUST NOT import the ecosystem algebra. **Check:** `grep "import Data.Profunctor (" src/PUI/Web/ demo/` is empty.
- **Application**: a web vocabulary, `PUI`'s public words and the do-block merges `Data.Profunctor.Row.*` (L4), nothing else. It MUST NOT import the module `Data.Profunctor` or `PUI` internals.
- A projection MUST be an argument of the mechanism that consumes it, never a loose `lcmap`/`rmap`. A shape no word fits signals missing vocabulary, never a reason to import from a lower layer.

### L17. Copy is a function, not a field
- A display whose content is text MUST take a read function (`text :: ({|r} -> String) -> PUI Web {|r} {|r}`) and no label. The function MUST be a named function of the business module. A field shown as stored uses `textAt @l`. There MUST be no formatter wrapper, view-side lambda or read adapter.
- Numeric displays (`linearProgress`, `progressBar`, `ratingDisplay`, and packaged ones such as order-dashboard's `gauge`) MUST take a read function too, and nothing else. Quantity editors keep their label as the field.
- A state field MUST exist because the app must hold it, not because a display wants a `String` (no `present<App>` normalization). A read several lines share is `derived (derivation @l f)`, not a field. **Check:** `npm run check-view-model` rejects any lambda in a `text` read.
- A status shows its case (`snackbar @"Card charged"`); its primed variant shows a line of what is known (`snackbar' @l line`). A copy function is the only function a `]{` leaf MAY take.

### L18. The view determines its business module's interface
- A business function MUST be typed at the row its line is fed, with no `Union`: read functions, transaction functions, case functions, normalizers and actions' `Aff` alike.
- An exported signature MUST NOT carry a constraint only a concrete row can discharge, such as `Eq`/`Ord` on a business type; options and keys are compared by `Data.Profunctor.Keyed.Structural`. *Rejected:* `listOf` passing `Union r () r` to every caller.
- `looped` re-feeds the whole row; a sub-record MUST be focused by the field that holds it, at a label the view names.
- A line reading one stored field MUST name it by label in the reading word's own slot, never `_.l`. Every reader that takes a function has a label variant (`textAt @l`, `providedAt @c @l`, …). **Check:** `npm run check-view-model` rejects `_.l`.
- A view compiled with a typed hole for every imported value MUST report each hole at the type the view gives it, with the tails (what only business functions reach) left unknown. A word MUST NOT take as a visible type argument a row its function or value argument already supplies. **Check:** `npm run check-determined`.

### L19. Line order: what draws leads, what wires trails
- A view line MUST start with what it draws, followed by a `#` chain of words that draw nothing (writing.md, *Formatting*).
- A word that draws nothing (a pane, a collection, `stepped`, `looped`, `with`, `edits`, `action`, `joined`, `introduced`, `supplied`, `continued`, `acknowledged`) MUST take the component it wraps as its last argument and be written trailing. It MUST NOT be published in a form that can only lead.
- A word that draws (an ocular, a framing component, `body`) leads with `$`. A decoration attaches to its element and never leads. Exception: `static (…)`.
- When a behaviour cannot be written trailing, the fix MUST be in the leaves. *Rejected:* `prefixed`/`suffixed`.

### L20. Design systems are interchangeable
- One business module MUST run under every vocabulary (`HTML`, `MDC2`, `MDC3`, `Shoelace`, `Fluent`, `Bootstrap`); twins differ only in the view. A shared concept MUST have the same name and signature in each.
- A catalogue's differences MUST appear under its own names, and its gaps MUST stay gaps: a twin MUST NOT build a missing leaf from a bare element.
- Every vocabulary MUST keep leaf protocols identical and enter through its own `body` (or `mounted`), which does that catalogue's page setup.
- **Check:** twins share their business module verbatim; the leaf-law bench checks each vocabulary's leaves on the real DOM.

### L21. Labels
- A component's rows MUST use the leaf's own label, its type argument. Application code MUST NOT use a canonical label (`value`, `clicked`, `event`). A leaf reading structured data takes a read function and MUST NOT make the app name rows by the leaf's private names. *Rejected:* rename adapters (`asField`/`asCase`).
- A leaf's label is the text it shows. An interaction MUST NOT take a `label:` option (two buttons are two cases), and an editor MUST NOT take a caption; other text goes to the primed variant, the same word with `'`. A leaf MUST NOT take an options record unless it needs one; optional presentation goes to the primed variant. Selector options MUST appear in the order written.
- Every view line MUST name exactly one anchor, in the anchor's own position (writing.md, *The anchor invariant*). A visible type argument MUST be a label or a list of labels, never a row; text that is not a label is a `String` value (`staticText`, `topAppBar`, `columnHeader`). **Check:** `npm run check-view-model` rejects a row declared in a view.
- Conditions are cases: no published word may make the app store a `Maybe`, or a `Boolean` that no Boolean editor edits. A `Boolean` MUST enter a row only through `checkbox`, `toggleSwitch` or `iconToggle`. *Rejected:* `optioned`.

### L22. Doc wording
- Docs MUST use their layer's words, each defined once, in the header the table names. PureScript and profunctor words are not redefined; a code name is defined by its doc comment alone.
- Prose MUST say *state* and *business module*, never *model*, *view model* or *event* (a DOM event stays a DOM event). Identifiers keep their names.
- Below the web vocabularies (algebra, `PUI`), prose MUST NOT use visual words (view, screen, render, display) or name specific leaves. No layer explains its words with a higher layer's: known/told/asked/done belong to the application.

  | Layer (where its words are defined) | Its words (each layer also uses those below it) |
  | --- | --- |
  | Algebra (`Data.Profunctor.Row`'s header) | record, variant, label, shape, diagonal/mixed, component, merge, operand, shared/owned, unit, residual operand, strength, pass/refine/replace, script, step, `≈`/`⊑` |
  | `PUI` (its header) | narration/interaction/transaction/conclusion, state, seed, pane, leaf, leaf protocol, arming, gate |
  | Web vocabularies (`PUI.Web`'s header) | element, a label as the copy it draws, the kinds of leaf (editor, display, status), design system, catalogue, vocabulary, twin |
  | Application (writing.md, *Terms*) | known/told/asked/done and their plain words (the row a line is fed, emitted case, outcome), read function, transaction function, case function, business module, tails |

### Admission gates

A proposed change passes these in order:
1. **Derivation** (L1).
2. **Laws** (L13), stated before any demo.
3. **Subsumption** (L14): delete what the new form makes derivable.
4. **Honesty** (L2, L6, L8): no dishonest instance, unjustified default, wire metadata or renamed ecosystem concept.
5. **Reachability** (L14); `Expr` stays the only nominal type in the L15 fixtures.
6. **Green stack** (L15).
7. **Sync**: library rules live here, application rules only in `.claude/skills/developing-bambik-apps/writing.md`. The only deployed restatements are demo/index.html's `#code-style` and `#tracing` notes and demo/workflow.html, a replay of writing.md's *Writing order*; update them when writing.md changes.

## Working in this repo

- Before changing a file, read its module header and the demos that reach the surface it changes (the **L15** contract). Fetch doc/variant-sugar.md or a script's header only if the change calls for it.
- Setup: `npm install`, `export PATH=$PWD/node_modules/.bin:$PATH`, `spago build`. `purs --version` must report `0.15.16 [development build ...]`.
- Keep `spago build -w` running in the background and read its output after each edit. It covers the library, the tests and the demos. It exits when stdin closes, so never redirect from `/dev/null`.
- Run only one watcher per `output/`. Parallel agents use `flock <lockfile> spago build` or git worktrees.
- `npm run dev [name|app|set …]` serves the demos at `http://127.0.0.1:1234/`.
- History is the git log, and up to 2026-11-19 `git show 14be75ce:CHANGELOG.md`. Notes on removed features go only in commit messages.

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
