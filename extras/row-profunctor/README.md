# extras/row-profunctor — a candidate standalone library

**This root is not an ecosystem complement, and not really bambik either.**
Two of its siblings, [`extras/profunctor`](../profunctor/README.md) and
`extras/variant`, claim `Data.Profunctor.*` and `Data.Variant.*` names
because they belong in those *existing* upstream families. This root claims
`Data.Profunctor.Row*` for something the ecosystem has no home for at all:
**row profunctors** — profunctors whose parameters are row types under
`Record` (the product) or `Variant` (the sum).

That is a general theory, not a UI one. It is the strongest candidate here
for extraction into **its own standalone package**, published on its own,
with bambik as merely its first client. Nothing in this root mentions
`PUI`, a carrier, the DOM, or a user — verified by `grep`: no module here
imports `PUI`, `PUI.Web`, `Effect`, or any carrier type.

The algebra — the four merge classes, their units and residual operands,
the strengths at one label (`focusField`, `focusCase`), the halves
(`atField`/`toField`/`atCase`/`toCase`), and the retentions (`joined`,
`untold`) — is stated in [`Data.Profunctor.Row`](Data/Profunctor/Row.purs)'s
header. Its laws are tested on the `PUI Effect` carrier in `test/Main.purs`
case by case and in `test/Exhaustive.purs` under a bound.

The same four shapes over a runtime key — the keyed square, one `μ` past
the rows — are a sibling root,
[`extras/keyed-profunctor`](../keyed-profunctor/README.md), which imports
from this one only `Data.Profunctor.Row`.

## What extraction would take

Not a rewrite — the module boundary is already clean — but three things worth
knowing before cutting a package:

1. **The carrier instances stay behind.** The merge instances live in `PUI`. That
   split is already enforced (this root has no `PUI` import), so extraction is
   a move, not a disentangling.
2. **No sibling root comes along.** The optics at one label are this
   root's, written over the merges (`focusField`, `focusCase`), and none
   of `extras/profunctor` or `extras/keyed-profunctor` is imported here: the row layer has no row form of the coined strengths
   or the co-strengths. (Each root here is
   named after the upstream package it belongs to or would become.)
3. **The toolchain pins come along, shallowly.** These modules import only
   the *standard* `variant` API (`inj`/`on`/`case_`/`match`), the
   fork's name `RowLabels` for upstream's `VariantTags` (the owned
   sides' runtime labels), and no `Prim.Variant`, but their signatures write variant rows in the
   fork's sugar (`p [ | v ] b`), which needs the pinned PureScript fork and
   the `Prim.Variant`-patched `variant`. Spelled `Variant v`, they would
   compile on stock PureScript, while the surface consumers write — the
   sugar and `.label` constructors — would still want the fork until it
   lands upstream.

   (Its sibling `extras/profunctor` is cleaner still: it uses no row sugar
   at all — positional `Tuple`/`Either` only — so it is fork-independent
   outright.)

Meanwhile `src/` holds the carrier and its vocabularies — `PUI`,
`PUI.Web`, `PUI.Web.*` — so the split already reads: **`src/` is the UI
library, `extras/` is the general algebra it stands on.**

## Building

Covered by the single glob `extras/**/*.purs` in the repo's `spago.dhall`.
An application consuming bambik as a spago git package needs
`.spago/bambik/<tag>/extras/*/Data/**/*.purs` in its own `sources`; without
it, its first merge fails to compile (spago globs a git dependency as
`.spago/<pkg>/<ver>/src/**/*.purs`, hardcoded, so modules outside `src/`
are otherwise never compiled). See the skill's `doc/bootstrap.md`.
