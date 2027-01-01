# Bambik

This is a research project exploring the idea of *profunctor user interfaces*: UIs written in [PureScript](https://www.purescript.org/) where UI is a row profunctor. It has two platforms: the web, built over a design system (Material Design 2 and 3, Shoelace, Fluent, Bootstrap, or plain HTML), and chat, where the other party is an LLM.

## Repository Structure

Each module documents itself in its header: its words, their signatures and their laws.

- **extras/row-profunctor/Data/Profunctor/Row.purs**: the algebra — the four shapes, their merges, units and strengths, and the six laws, read per shape; **Row/{RecordToRecord,RecordToVariant,VariantToVariant,VariantToRecord}.purs**: the qualified-`do` module of each merge.
- **extras/profunctor/Data/Profunctor/Zero.purs**: the profunctor's zero, every merge's unit operand; **Ocular.purs** beside it: a wrapper at every type.
- **extras/keyed-profunctor/Data/Profunctor/Keyed.purs**: the keyed square's floor — the four shapes over a runtime key, for collections; **Keyed/{ArrayToArray,ArrayToItem,ItemToItem,ItemToArray}.purs**: one shape each (`}{`, `}[`, `][`, `]{`), which a member has in its form at rows (the floor's *The forms*); **Keyed/Structural.purs**: structural equality and order of plain values, so no business type need close `Eq`/`Ord`.
- **extras/variant/Data/Variant/Case.purs**: the case label of a variant value, read at runtime; **Distribute.purs** beside it: a record put into every case of a variant.
- Each extras package but variant has a README.md.
- **src/PUI.purs**: `PUI`, the loop `looped`, the host-neutral vocabulary, and the plumbing the vocabularies build on (its export list keeps them apart); its header is `PUI`'s contract.
- **src/PUI/Web.purs** (+ .js): `PUI Web` and the element-neutral web vocabulary.
- **src/PUI/Web/HTML.purs**, **SVG.purs**: the plain-HTML floor, and the drawing vocabulary: shapes drawn from numbers a read function gives, written beside any design system's. Its header states its basis, laws and gaps; what a drawing asks is `PUI.Web`'s pointer words, the drag (`dragged`) among them.
- **src/PUI/Web/{MDC2,MDC3,Shoelace,Fluent,Bootstrap}.purs** (+ .js): the design-system vocabularies. Each offers what its design system has, in its own wording (guardrail L20); each header states its basis, page setup, exclusives and gaps.
- **src/PUI/Chat.purs**: `PUI Chat` and its vocabulary: the host whose other party is an LLM, mounted as a session (`outline`, `present`, `perform`, and for the driver's own moves `watched`, `befall`, `wakes`) instead of a page. Its header states the chat layer's words, the session's laws, the turn of a conversation with an LLM and the conversation as a whole; test/Chat.purs, test/Turn.purs and test/Conversation.purs check them under `spago test`; **demo/chat/** is its suite, applications with no page (thermostat, table-booking, pizza-order, taxi-line and the larger ticket-desk), each a business module with a script that is a chat (`Chat.purs`, typed in the terminal), a call (`Call.purs`, a chat held by voice), or one of each (table-booking); and it knows no LLM and no way of reaching the person. **src/PUI/Chat/Call.purs** is the call's catalogue beside it: what only a call has (`waits`, `loses`), the words that mean the same typed or spoken staying `PUI.Chat`'s; a script that imports it is a call. **src/PUI/Chat/Claude.purs** (+ .js) is its port to Claude: `claudeChat` and `claudeCall`, the mounts a script calls for the terminal and for a call, with a driver that keeps no earlier document — each request is the application's outline, the conversation so far (both cached, since neither is rewritten) and the current document, nothing else. The loop is `PUI.Chat`'s own `conversation` and `turn`, written over a way to ask and a way to reach the person and checked against scripted replies; the Claude module adds the request, the prompt and the prices, and its .js holds only the SDK call. **src/PUI/Chat/Terminal.purs**, **Voice.purs** (+ .js each) are how the person is reached: the terminal of a chat, and the voice of a call, a page the process serves with speech recognized and read aloud by the browser. A chat and a call are different scripts, each saying which it is at its mount: what a call needs (one thing asked at a time, what was heard said back, silence and hanging up answered) is its script's to make sure of, not the prompt's. scripts/smoke/tests/voice-call.mjs checks the voice of a call against its page. `npm run chat` and `npm run call` (scripts/chat.mjs) run an application's `Chat.purs` and `Call.purs`. The guardrails hold for it as for the web; what each comes to in chat is in its header.
- **test/**: Main.purs (the laws, case by case), Exhaustive.purs (the merge laws, checked exhaustively under a bound), Nested.purs (a structure nested in itself), Observing.purs (probe handles, and `Bare`, the tests' own host: it knows the scope and places nothing). The three headers list the laws checked; the rest is test code, run by `spago test`, not read.
- **demo/7guis/**, **demo/nguis/**: the demo suites; doc/7guis-comparison.md measures 7GUIs against other frameworks. **demo/diner/**: Diner, the example of a larger application — where each 7GUIs and nGUIs demo is one small task. It is also the benchmark: doc/benchmark-plan.md and `Diner.Service`'s header.
- **demo/laws/**: the leaf-law benches.
- **demo/index.html**: the demo index; its *Start here* is the reading order through the demos. **demo/page.js**: the demo page chrome, documented in its header.
- **scripts/**: the demo registry, bundler, dev server, checks, smoke tests, part tests and benchmark; each script's header is its manual, and package.json names the `npm run` command that runs it. The benchmark (`npm run bench`) takes about 30 minutes and is not part of L15. The header of scripts/demos.mjs holds the registry and the naming conventions (one app per directory, twins, module names).
- **.claude/skills/developing-bambik-apps/**: the authoring skill, shipped with each release. **writing.md**: how application code is written, demos included — terms, the four shapes and the rows of the app's cycle, the pipeline, app shape, code style, and tracing and the starvation watchdog (*When it does not propagate*); read it before writing or reviewing a demo. Application rules live only there, library rules only here; when it changes, update its deployed restatements: demo/index.html's `#code-style` and `#tracing` notes and demo/workflow.html, a replay of its *Writing order*. **bootstrap.md**: the pins and how an application consumes the library (*Pins*, *Troubleshooting*), the single source of truth for the fork and variant-library versions. **building.md**: dev mode, verification in a headless browser, bundling. Its watcher rules and bootstrap.md's toolchain check hold in this repo too.
- **.claude/skills/publish-demos/**, **.claude/skills/release/**: the procedures for publishing the demos and cutting a release, run on demand as `/publish-demos` and `/release`. Neither ships with a release.
- **doc/**: **variant-sugar.md**, the forked compiler — what it adds and why, the three sugar forms and their desugarings; read it first, since the rest of the repo is written in its notation. The other files are optional: **presentation-20min.md** is an older talk kept for the archive, which predates the current `PUI` and the present vocabularies.
- **History**: the git log, and up to 2026-11-19 `git show 14be75ce:CHANGELOG.md`. Notes on removed features go only in commit messages.

## Development Guardrails

Normative: a change that breaks a MUST, MUST NOT or MAY is wrong even if it works. *Rejected:* names an excluded design; a rule's reasoning sits in the header of the module it concerns.

L1–L22 hold on every platform and are written in no platform's words: they speak of the host, the other party, leaves and shapes. What each rule comes to on a platform is stated in that platform's words in the header of its root module (`PUI.Web`, `PUI.Chat`), under *The guardrails on the web* and *The guardrails in chat*: each note there names the rule it instantiates and is as normative as that rule.

> A UI component is a row profunctor. Every feature is structure on the one core type — an instance, a plain combinator or a law — never machinery beside it.

### L1. One core type
- `newtype PUI m i o = PUI (m (Registration i o))`; `Registration`, `Feed`, `Emit`, `Step`, `Answer` are defined in `src/PUI.purs`.
- A feed or emission is one synchronous step. Its answer completes when the runs it started are over; a component MUST NOT learn that any other way.
- A component that passes a feed or emission on MUST pass its answer back. Answers travel only through the registration's continuation and leg.
- Every feature MUST be an instance of a class on `PUI m`, a plain combinator over such instances, or a law relating them. There MUST be no runtime beside the type: no scheduler, store, context registry or lifecycle machine.
- The one record kept beside the type is the **scope** of a subtree: whether the subtree is on the host, put aside, or gone. It MUST stay a record, not a machine: it has no state but those three, it schedules nothing and it decides nothing. Only what holds a subtree changes its scope: a pane suspends and resumes its content's, a collection cancels a leaver's, and a mount opens the root. `looped` opens one for its body and never changes it: a mark that the subtree stands inside the loop, read by the one watchdog that must know (L14).
- Whether a subtree is on the host MUST be decided there and nowhere else; everything else follows the scope. A host MUST place by it: aside while it is suspended, back when it is resumed, away when it is the one cancelled (`Scoped`, `Hosting`). A word that originates emissions with no cause in a feed, or holds something of the host's, MUST go quiet while its scope is suspended and let go when it ends. An application MUST NOT be given a scope, and no word may offer it a hook on being shown or removed (L11).
- A new class or combinator MUST first be located in standard algebra, and what is found there MUST keep its name; a new concept MUST come with a proof of irreducibility. *Model proof:* `looped`.

### L2. Generic in `p`, honest instances
- `Data.Profunctor.*` MUST stay generic in `p`. Its laws MUST be testable with nothing placed: on `PUI Effect`, and where a law needs the scope or a place for items, on `PUI` over the tests' own `m`, which is the reader of the scope and nothing more.
- A class MUST NOT get an instance a `p` cannot honestly support. A missing instance records a fact about that `p` and MUST stay missing: `(->)` has no `announce` or `looped`.

### L3. Four component shapes
- A row is a record `{ … }` or a variant `[ … ]`, so a component has one of four shapes: `}{`, `}[`, `][`, `]{`. There MUST be no fifth.
- Every exported component MUST have one of the four shapes. `Data.Profunctor.Row`'s header lists each shape's words and MUST be updated when they change.
- In `PUI` the shapes are the arrows of `looped`'s cycle: narration, interaction, transaction, conclusion. The application calls the rows between them known, told, asked, done. Docs MUST use these words (L22).
- An `Ocular` is a wrapper at any type, `forall a b. p a b -> p a b`. It MUST satisfy `ocular (merge w v) = merge (ocular w) v` and MUST NOT take a label. An ocular limited to one shape says so in its signature, not through a named sub-type.
- A wrapper that breaks that law, one that observes the flow, MUST NOT be typed or exported as an ocular: its signature is written out and it states a protocol of its own. No type tells the two apart; the law is the test. *Rejected:* a class limiting where an ocular applies (`RowShaped`, `Collected`), which refused no wrong program.
- On a diagonal (`}{`, `][`) a line MUST pass its row or make it more definite, never less; the merge (L4) is the only other operation. Every diagonal word is a pass, refine or replace, and a new one MUST name which.
- A word that holds its content in one field `@l` is a component, not an ocular. A framing word that takes no label MUST wrap only content that edits nothing, never an editing leaf or the whole app.

### L4. The merge law
- Every merge MUST take exactly two operands. A **disjoint** side is three rows, the merge's the disjoint union of the operands', related by the one class `DisjointUnion`; a **shared** side is one repeated row variable.
- A side is shared or disjoint by its own row and position alone, never by the other side: a record input is shared (a record is copied), a variant input is disjoint (a case has one operand answering it), a record output is disjoint (a row is put together from each operand's fields), a variant output is shared (an emitted case is a case of any wider row). A shape's merge is its input's half with its output's: `}{` shared/disjoint, `}[` shared/shared, `][` disjoint/shared, `]{` disjoint/disjoint. There MUST be no exception to this table, and no second class for a disjoint side.
- A `do` block MUST be its shape's merge, never a second primitive: `AllOf.do` = `recordToRecord`, `OneOf.do` = `variantToVariant`, `EachOf.do` = `variantToRecord`, and `AnyOf.do` = `recordToVariant` with each operand widened to the cases of both. Components fed their own cases and each emitting the same whole row have no merge, since their output rows are not disjoint: their cases are made one at `][`, and a line has one conclusion. *Rejected:* the fanin (`EitherOf.do`), a block that was no merge of the algebra.
- **Tensor law** (`Data.Profunctor.Row`, *The tensor law*): a merge is a tensor on a disjoint side and uses a free map on a shared one (`a → a × a` on a record input, `b + b → b` on a variant output). A new merge MUST take this form and name its shared sides and the free maps that allow the sharing.
- No merge class has `Category` above it: a merge needs only `Profunctor`, and a word asks for `Category` where it is written with `identity` (a residual operand, a strength). `PUI` MUST NOT instantiate a strength or a co-strength (`Strong`, `Choice`, `Costrong`, `Cochoice`); a strength is written over its merge, and the one loop is `looped`. *Rejected:* classes for the mixed strengths and the co-strengths (`Resolving`, `Retaining`, `Coresolving`, `Coretaining`), which no word was written over. **Check:** `grep -rEn "^import Data\.Profunctor\.(Strong|Choice|Costrong|Cochoice)\b" src/ demo/ extras/*/Data/Profunctor/` is empty, and no dependency list names `profunctor-lenses`.
- A merge's emissions MUST be trimmed to their declared row before the gates combine them.

### L5. Units
- A merge MUST NOT have a unit of its own, as a class member or as a named word. Where a profunctor is also a zero profunctor (`Data.Profunctor.Zero`, `none`: `ArrowZero`'s `zeroArrow` over `Profunctor`), `none` is the unit operand of every merge, at the type open where the merge's side is shared and empty where it is disjoint; `identity` is no unit. A residual operand is `identity` under the half of each disjoint side of its merge (`toField` on a disjoint output, `atCase` on a disjoint input), written so where it is used, and has no name of its own; a merge with no disjoint side has none. `merge f none ≈ f` MUST hold at every shape (test/Exhaustive.purs).
- A record gate MUST treat a zero-field contribution as no contribution, so an operand with no field, emitting or silent, is the same operand beside a merge.
- Only `announce` emits at registration.

### L6. Record gates
- A gate MUST withhold until every field's producer has spoken, then retain the last-known values. A zero-field operand is already satisfied and inert, so `identity`, a silent leaf and an announcing one are the same operand.
- A step MUST emit when every operand it fed answered in it, or when it restated the merge's operands; otherwise it MUST emit nothing and keep what it learnt. A merge fed a record feeds every operand; a merge fed a variant feeds one. This rule MUST be implemented once, where the gates run (`recordGate`), for both merges with a record output.
- A gate MUST NOT open on its own: not with invented data, and not by the mere fact of registering. It opens only on what its producers say. *Rejected:* type-derived seeds (`Initial`/`Default`), auto-announcing leaves, `Maybe initial` slots in wiring.

### L7. Starting and closing an app
- Every vocabulary's mount MUST demand `PUI m {} []` at its platform's `m`, start it with `begun`'s one `{}`, emitted at registration (every mount is `mounted (begun >>> app)`), and listen with `case_`. `closed` is the only exit; an app left open MUST fail at its mount.
- `looped` MUST be seeded by a term the caller supplies (`# looped # with <seed>`, or `feeds @l` above it). An unseeded `looped` MUST be a compile error at the mount that names the fields. A line concluded by folds (`# folded ( EachOf.do … )`) is seeded by the folds' own initial values and takes no `with`: every `fold` MUST be given its initial value by the caller, a named value of the business module, and the row they make MUST be fed on the line's first feed, never at registration; a later feed restates the row they hold.
- That `{}` is the only one: the host MUST NOT feed a mounted component, and a cue (`PUI m [] [ l :: {} ]`, the label the application's name for what the occasion starts) is never fed: cues merge as `][` operands do, and what follows takes the case. A seed is not an `announce`.
- An app MUST have at most one loop, `looped` or `folded`, never one inside another. `feeds @l` MUST stand above the loop, never inside it.
- Interactions, transactions (confirmations, then actions) and a conclusion MUST be written as one line, in that order: `( … ) # stepped`, which ends in one conclusion, or with its conclusions the operands of a `]{` merge, `( … ) # folded ( EachOf.do … )`. Transactions concluded differently stand on lines of their own. Every transaction on that line MUST be an action or a confirmation, the transaction that waits for the other party.
- What becomes known MUST be decided at `][`, or by a `fold`, which decides its own field from its case's payload and what the field was and nothing else (`fold @l @c initial next`); cases that change one field are made one case at `][`. No other `]{` leaf and no `}[` leaf may take a function that decides it. An edit with consequences MUST be `edits @l`, never a function mapped over an editing leaf's line. An interaction MUST NOT be seeded.

### L8. Plain values on the wire
- Emissions MUST be plain business values: no metadata, transiency flags, dirty bits or wrapper types. Temporal meaning MUST be derived from time (quiescence, the registration moment). *Rejected:* `New`, a wrapper carrying a continuity `Boolean`.

### L9. Collection identity
- An item's identity MUST be a field `@l` of its row, never something the host assigns, holds or gives back.
- Where `PUI` owns identity it MUST be unforgeable: in `focusArray` the item is typed at its whole row, key included, and `PUI` re-sets the key on every emission.
- A collection MUST be written at rows: its array is a field of a record, or read off the row by a function, and an item fed one at a time is the payload of a case. No word an application writes is fed or emits a bare array or a bare item, except `focusArray` as the content of a component that holds the array's field.

### L10. Direct wiring, no reconciliation
- There MUST be no reconciliation: no comparing what the host holds with what it should hold, no writing it out whole to find the difference, and no runtime reconstruction of what the program already states. A feed updates exactly what the wiring reaches; code order is the host's order.
- Structure MUST be fed as data through retaining collection members. Structure that varies is data too: a variant says which kind a part is, and a pane per case shows it. *Rejected:* a word that rebuilds a part whole from a function of the row (`dynamic`), which kept nothing of what it replaced and needed a host to build what was not known when the component was built.
- A vocabulary MUST NOT offer a second way to write what the other party gets: no template language, and no word that takes structure as a string. A string an application passes is copy, never structure.

### L11. No global state
- Nothing is global: beyond the store and the registry L1 excludes, there MUST be no dispatcher, message bus or subscription registry, and no handle on the host given to the application. All communication travels the wiring: composition, merges, `looped`. The one state kept at module level is the diagnostics' (`PUI`'s sink and its two switches): an instrument a mount installs; nothing a component is fed or emits may depend on it.
- A vocabulary MUST NOT act on its host at import time; setup belongs to its mount.

### L12. No forced nominal types
- The vocabulary MUST NOT force a nominal type on the app: rows use labels, options are anonymous records, durations are `{ ms :: Number }` (not `Milliseconds`), and a choice's options carry variant-row values, not strings as enums. *Rejected:* `labeled`.
- A nominal type MAY enter the L15 fixtures only where the language asks for one: at a type that contains itself, which no synonym can name. A row nested in its own kind is then a newtype over the row, with nothing else in it, which a row holds only as the items of the array `atArrayNested` names (`Subfolder`); a type no row holds is `data` (`Expr`). A nominal type MUST NOT enter them anywhere else.

### L13. Laws and named failures
- A combinator counts as vocabulary only with its laws in its module header, stated before any demo uses it. The six shape laws are in `Data.Profunctor.Row` (*The laws*). Value-level laws run in `spago test`; laws only a host can show run against that host.
- A law of the algebra MUST follow from the row shapes alone. What a vocabulary's leaves promise beyond that is leaf protocol, checked against each platform's host and by test/Exhaustive.purs.
- A wrong program MUST fail with a name: a compile error where types can carry the judgment, a named runtime watchdog where they cannot.
- A combinator MUST NOT discard emissions unless they have nowhere to go. There is no counit beside `closed` (L7).

### L14. Small by rule
- A word MUST be deleted if another subsumes it, if it is only a narrowing or widening coercion (inline it), or if another rule forbids its only use.
- What the app must hold MUST be a state field; emitted cases MUST be handled in the app's loop. A word MUST NOT hold application state outside the state row, nor fold emitted cases outside the loop. A `fold` holds one field of the state row, its own, and MUST stand only in the block `folded` takes: each field of that row has exactly one operand holding it and each case done exactly one operand answering it (`DisjointUnion`, L4), so the row they make is the state row and nothing is held beside it. A collection fed one item at a time keeps what it was fed, so it MUST stand where there is no state to keep in step: in a line an interaction feeds, never inside `looped`, where it fails by name when it is built (L13).
- The host environment MUST NOT be a source: facts of the host are read into the row beside the state (`reading @l`, `stamping @l`), and a platform's vocabulary names each fact it has once per form. *Rejected:* `clock @l`.
- What the library covers is the wiring between the state and the other party, and its algebra. A vocabulary MUST NOT offer what an application can have without it; each platform's header lists what that excludes.

### L15. Demos are the contract
- The suites under `demo/` are the compatibility fixtures, each platform's named in its header. Every library change MUST leave every demo compiling and behaving correctly, and MUST pass these before merging:
  1. `spago build`
  2. `spago test`
  3. `npm run bundle-demos`
  4. `npm run smoke`
- A demo MAY change only when it is the subject of the change. A library change that forces demo edits is an **API break**: deliberate, documented, and applied to all demos and docs in one change.
- Coverage MUST NOT shrink: every new word lands with a demo and a law test or bench row.

### L16. The import tower
Three layers, each checkable by grep:
- **Algebra** (`PUI`, `Data.Profunctor.Row.*`, `Data.Profunctor.Zero`, `Data.Profunctor.Ocular`, `Data.Profunctor.Keyed.*`): the only layer that imports the module `Data.Profunctor`. It MUST NOT import its `.Strong`, `.Choice`, `.Costrong` or `.Cochoice` siblings.
- **Vocabulary** (a platform's modules under `src/PUI/`, packaged components): built from `PUI` and the row vocabulary (`Data.Profunctor.Row`, `Data.Profunctor.Keyed.Structural`). It MUST NOT import the ecosystem algebra. **Check:** `grep -r "import Data.Profunctor (" src/PUI/*/ src/PUI/Chat.purs demo/` is empty.
- **Application**: from the library, one vocabulary and the modules of its platform that are for applications, `PUI`'s public words and the do-block merges `Data.Profunctor.Row.*` (L4), nothing else. It MUST NOT import the module `Data.Profunctor` or `PUI` internals. **Check:** `grep "focusField\|focusCase" demo/` is empty.
- A projection MUST be an argument of the mechanism that consumes it, never a loose `lcmap`/`rmap`. A shape no word fits signals missing vocabulary, never a reason to import from a lower layer.

### L17. Copy is a function, not a field
- A `}{` leaf that only tells text MUST take a read function, `({|r} -> String) -> PUI m {|r} {|r}`, and no label. The function MUST be a named function of the business module. A field told as stored uses the leaf's label sibling. There MUST be no formatter wrapper, lambda in the vocabulary module or read adapter.
- A leaf that tells a number MUST take a read function too, and nothing else. A leaf that edits a quantity keeps its label as the field.
- A state field MUST exist because the app must hold it, not because a leaf wants a `String` (no `present<App>` normalization). A read several lines share is `derived (derivation @l f)`, not a field.
- A `]{` leaf tells its case, the label being the copy; a form that takes a line tells a line of its case's payload. A copy function is the only function a `]{` leaf MAY take.

### L18. The vocabulary module determines its business module's interface
- An application is two modules: its **business module**, which names no vocabulary, and its **vocabulary module**, the lines written in one vocabulary. A business function MUST be typed at the row its line is fed, with no `Union`: read functions, transaction functions, case functions, normalizers and actions' `Aff` alike.
- An exported signature MUST NOT carry a constraint only a concrete row can discharge, such as `Eq`/`Ord` on a business type; options and keys are compared by `Data.Profunctor.Keyed.Structural`. *Rejected:* `listOf` passing `Union r () r` to every caller.
- `looped` re-feeds the whole row; a sub-record MUST be focused by the field that holds it, at a label the vocabulary module names.
- A line reading one stored field MUST name it by label in the reading word's own slot, never `_.l`. Every reader that takes a function has a label variant (`providedAt @c @l`, …).
- A vocabulary module compiled with a typed hole for every imported value MUST report each hole at the type its lines give it, with the tails (what only business functions reach) left unknown.

### L19. Line order: what shows leads, what wires trails
- A word **shows** when it puts something before the other party. A line MUST start with its leaf, or with a wrapper that shows, followed by a `#` chain of wrappers that show nothing. A leaf leads whether or not it shows (`capture`).
- A wrapper that shows nothing (a pane, a collection, `stepped`, `looped`, `with`, `edits`, `action`, `introduced`, `supplied`, `continued`, `acknowledged`) MUST take the component it wraps as its last argument and be written trailing. It MUST NOT be published in a form that can only lead.
- Where a catalogue has an element that is a list of items and nothing else, that element is the collection: it shows, so it leads, and takes the key of an item as its type argument, its rows as a read function or, in its `…At` form, as the field that holds them, and the line of one item as its content, so that its type is what says its rows are an `Array`. A catalogue MUST NOT offer that element as a plain frame as well. A collection under any other element is `PUI`'s trailing word. *Rejected:* a collection form of every element, which multiplied each element by each form and left an application's own frames without one.
- A wrapper that shows (an ocular, a framing component, a mount) leads with `$`. A decoration, an ocular that builds nothing of its own, attaches to its leaf and never leads. Exception: `static (…)`.
- When a behaviour cannot be written trailing, the fix MUST be in the leaves. *Rejected:* `prefixed`/`suffixed`.

### L20. Platforms and design systems differ
- A **platform** is a kind of other party, with its own host monad `m` in `PUI m`. A **design system** is one catalogue of a platform; a platform MAY have one or several. Each platform's header lists its catalogues.
- What is shared, across platforms and design systems alike, is `PUI`: the four shapes, the loop, the panes, the collections, a list given up front (`each`), `action`, `stepped` and the leaf protocols. A word that means the same everywhere MUST be `PUI`'s, defined there once; a vocabulary MUST NOT redefine it, and every vocabulary MUST keep the leaf protocols identical.
- A platform's leaves MUST be named in that platform's own terms, and its vocabulary MUST NOT mirror another platform's. A leaf shows in its platform's way, so it is never `PUI`'s, and a plain word that fits two platforms MAY name a leaf in each, as names may coincide between catalogues. *Rejected:* one platform's vocabulary mirroring another's leaf for leaf.
- Design systems differ too, and there is no parity to keep, in leaves or in names: a catalogue offers what its design system has, in that system's own wording, and a concept two catalogues both have MAY be named and typed differently in each. Names that coincide are a convenience, not a duty. A gap MUST stay a gap: a vocabulary MUST NOT build a leaf its catalogue lacks from lower-level parts, and a leaf MUST NOT be added only because another catalogue has it.
- A business module MAY run under any vocabulary that has the leaves its lines need. Two vocabulary modules of one business module are **twins**: they MUST share it verbatim and differ in nothing else. No demo is owed a twin.
- **Check:** twins share their business module verbatim.

### L21. Labels
- A component's rows MUST use the leaf's own label, its type argument. Application code MUST NOT use a canonical label (`value`, `clicked`, `event`). A leaf reading structured data takes a read function and MUST NOT make the app name rows by the leaf's private names. *Rejected:* rename adapters (`asField`/`asCase`).
- A leaf's label is the text it shows. An interaction MUST NOT take a `label:` option (two interactions are two cases), and an editing leaf MUST NOT take a caption; other text goes to the primed variant, the same word with `'`, where a leaf has both forms. A leaf MUST NOT take an options record unless it needs one; optional presentation goes to the primed variant. A choice's options MUST appear in the order written.
- Every line MUST name exactly one **anchor**, in the anchor's own position (a `fold` line's anchor is its field; the case it folds is named after it, so that both its rows are closed by labels, L18). The anchor says what the line is: a field (the type argument of a leaf that edits or holds one), a case (the type argument of an interaction, a pane or a `]{` leaf), a read function (the positional argument of a leaf that only tells), or nothing (a line that edits nothing). A visible type argument MUST be a label or a list of labels, never a row; text that is not a label is a `String` value.
- Conditions are cases: no published word may make the app store a `Maybe`, or a `Boolean` that no leaf edits. A `Boolean` MUST enter a row only through a leaf that edits one. *Rejected:* `optioned`.

### L22. Doc wording
- Docs MUST use their layer's words, each defined once, in the place the table names. PureScript and profunctor words are not redefined; a code name is defined by its doc comment alone.
- Prose MUST say *state* and *business module*: never *model* or *view model* for the state, and never *event* for an emitted case (a host's own event keeps the host's name for it). A platform MAY use *model* in a sense of its own. Identifiers keep their names.
- Below the vocabularies (algebra, `PUI`), and in L1–L22, prose MUST NOT use a platform's words or name a platform's leaves. No layer explains its words with a higher layer's: known/told/asked/done belong to the application.

  | Layer (where its words are defined) | Its words (each layer also uses those below it) |
  | --- | --- |
  | Algebra (`Data.Profunctor.Row`'s header; ocular in `Data.Profunctor.Ocular`'s) | record, variant, label, shape, diagonal/mixed, component, merge, operand, shared/disjoint, unit, residual operand, strength, ocular, pass/refine/replace, script, step, `≈`/`⊑` |
  | `PUI` (its header) | narration/interaction/transaction/conclusion, state, seed, pane, leaf, leaf protocol, arming, gate, host, scope |
  | Any vocabulary (these guardrails) | platform, other party, design system, catalogue, vocabulary, mount (L20); business module, vocabulary module, twin (L18, L20); shows (L19); anchor (L21); confirmation (L7) |
  | A platform's vocabulary (its header: `PUI.Web`'s, `PUI.Chat`'s) | that platform's words |
  | Application (writing.md, *Terms*) | known/told/asked/done and their plain words (the row a line is fed, emitted case, outcome), read function, transaction function, case function, tails |
