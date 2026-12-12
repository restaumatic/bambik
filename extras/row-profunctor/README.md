# extras/row-profunctor — a candidate standalone library

**This root is not an ecosystem complement, and not really bambik either.**
Its two siblings, [`extras/profunctor`](../profunctor/README.md) and
[`extras/lenses`](../lenses/README.md), claim `Data.Profunctor.*` and
`Data.Lens.*` names because they belong in those *existing* upstream
families. This root claims `Data.Profunctor.Row*` for something the ecosystem
has no home for at all: **row profunctors** — profunctors whose parameters are
row types under `Record` (the product) or `Variant` (the sum).

That is a general theory, not a UI one. It is the strongest candidate here for
extraction into **its own standalone package**, published on its own, with
bambik as merely its first client.

## Why it stands alone

Nothing in this root mentions `PUI`, a carrier, the DOM, or a user — verified
by `grep`: no module here imports `PUI`, `PUI.Web`, `Effect`, or any carrier
type. What this root defines is a general algebra:

- **Four merge classes**, one per shape, each the label-strictified
  `(M, N)`-monoidal structure for `M, N ∈ {×, +}`, symmetric and
  associative, so every shape is a commutative semigroup on labelled rows;
  the two diagonal ones have `Category` above them, whose `identity` is
  their residual operand and so their unit.

The same four shapes over a runtime key — the keyed square, one `μ` past the
rows — are a sibling root, [`extras/keyed-profunctor`](../keyed-profunctor/README.md),
which imports from this one only the two diagonal merges.

Every one of those is stated for an arbitrary profunctor `p`. The laws are in
the module headers and are **value-testable on `PUI Effect` probes**, which is
how the `spago test` suite exercises them without a DOM.

| Module | Holds |
|---|---|
| `Data.Profunctor.Row` | the shared floor: the row-constraint vocabulary (`JoinedCases` and its label list `+` among it), `exactRow`, and every one-sided word — `atField`/`toField`, `atCase`/`toCase`, `settled` |
| `Data.Profunctor.Row.RecordToRecord` | the `× → ×` merge, `focusField`; beside the wire (`recordToRecord block identity`) it is the strength at row granularity |
| `Data.Profunctor.Row.VariantToVariant` | the `+ → +` merge, `focusCase`; beside the wire (`variantToVariant block identity`), likewise |
| `Data.Profunctor.Row.RecordToVariant` | the `× → +` merge, `joined` (over the `× → ×` merge) |
| `Data.Profunctor.Row.VariantToRecord` | the `+ → ×` merge, `unshown` |

## What extraction would take

Not a rewrite — the module boundary is already clean — but three things worth
knowing before cutting a package:

1. **The carrier instances stay behind.** The merge instances live in `PUI`. That
   split is already enforced (this root has no `PUI` import), so extraction is
   a move, not a disentangling.
2. **No sibling root comes along.** The optics at one label are this
   root's, written over the merges (`focusField`, `focusCase`), and none
   of `extras/lenses`, `extras/profunctor`, `extras/structural` or
   `extras/keyed-profunctor` is imported here: the row layer has no row form of
   the coined strengths, co-strengths or their optics. (Each root here is
   named after the upstream package it belongs to or would become.)
3. **The toolchain pins come along, shallowly.** These modules import only
   the *standard* `Data.Variant` API (`inj`/`on`/`case_`/`expand`/`Contractable`)
   and no `Prim.Variant`, but their signatures write variant rows in the
   fork's sugar (`p [ | v ] b`), which needs the pinned PureScript fork and
   the `Prim.Variant`-patched `variant`. Spelled `Variant v`, they would
   compile on stock PureScript, while the surface consumers write — the
   sugar and `.label` constructors — would still want the fork until it
   lands upstream.

   (Its two sibling roots are cleaner still: `extras/profunctor` and
   `extras/lenses` use no row sugar at all — positional `Tuple`/`Either`
   only — so they are fork-independent outright.)

Meanwhile `src/` holds the carrier and its vocabularies — `PUI`,
`PUI.Web`, `PUI.Web.*` — so the split already reads: **`src/` is the UI
library, `extras/` is the general algebra it stands on.**

## Building

Covered by the single glob `extras/**/*.purs` in the repo's `spago.dhall`.

This root matters most to a consuming application: **`Data.Profunctor.Row.RecordToRecord`
and its three siblings are what an app imports to write a `.do` merge**, so an
app missing the `extras` glob fails on its own first merge, not on some library
internal. Spago globs a git dependency as `.spago/<pkg>/<ver>/src/**/*.purs`,
hardcoded, so modules outside `src/` are otherwise never compiled. See the
skill's `bootstrap.md`.
