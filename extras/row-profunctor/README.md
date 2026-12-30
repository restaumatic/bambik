# extras/row-profunctor — a candidate standalone library

This package defines **row profunctors** — profunctors whose parameters are
row types under `Record` (the product) or `Variant` (the sum). It claims
`Data.Profunctor.Row*` for something the ecosystem has no existing home
for. A sibling package, `extras/variant`, claims a `Data.Variant.*`
name instead because it belongs in that existing upstream family.

The algebra here is general, not specific to its first client, and a
candidate for extraction into its own standalone package with bambik as
that client. No module here imports from outside `extras/`, nor `Effect`.

The algebra — the four merge classes, their units and residual operands,
the strengths at one label (`focusField`, `focusCase`), the halves
(`atField`/`toField`/`atCase`/`toCase`) — is stated in [`Data.Profunctor.Row`](Data/Profunctor/Row.purs)'s
header. Its laws are tested case by case in `test/Main.purs` and, over every
script to a bound, in `test/Exhaustive.purs`.

The same four shapes over a runtime key — the keyed square, one `μ` past
the rows — are a sibling package,
[`extras/keyed-profunctor`](../keyed-profunctor/README.md), which imports
from this one only `Data.Profunctor.Row`.

## What extraction would take

Not a rewrite — the module boundary is already in place — but three things worth
knowing before cutting a package:

1. **No instance comes along.** The package defines the four merge classes
   and no instance of them, and imports nothing of its client, so extraction
   is a move, not a disentangling.
2. **No sibling package comes along.** The optics at one label are this
   package's, written over the merges (`focusField`, `focusCase`), and nothing
   of `extras/keyed-profunctor` is imported here. There is no strength
   class and no co-strength: a strength is its merge beside the
   residual operand. (Each package here is
   named after the upstream package it belongs to or would become.)
3. **The toolchain pins come along, shallowly.** These modules import only
   the *standard* `variant` API (`inj`/`on`/`case_`/`match`), the
   fork's name `RowLabels` for upstream's `VariantTags` (the disjoint
   sides' runtime labels), and no `Prim.Variant`, but their signatures write variant rows in the
   fork's sugar (`p [ | v ] b`), which needs the pinned PureScript fork and
   the `Prim.Variant`-patched `variant`. Spelled `Variant v`, they would
   compile on stock PureScript, while the surface consumers write — the
   sugar and `.label` constructors — would still want the fork until it
   lands upstream.

## Building

Covered by the single glob `extras/**/*.purs` in the repo's `spago.dhall`.
A project consuming bambik as a spago git package needs
`.spago/bambik/<tag>/extras/*/Data/**/*.purs` in its own `sources`; without
it, its first merge fails to compile (spago globs a git dependency as
`.spago/<pkg>/<ver>/src/**/*.purs`, hardcoded, so modules outside `src/`
are otherwise never compiled). See [the skill's `bootstrap.md`](../../.claude/skills/developing-bambik-apps/bootstrap.md).
