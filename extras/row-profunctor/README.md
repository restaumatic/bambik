# extras/row-profunctor — a candidate standalone library

**This root is not an ecosystem complement, and not really bambik either.**
Two of its siblings, [`extras/profunctor`](../profunctor/README.md) and
`extras/variant`, claim `Data.Profunctor.*` and `Data.Variant.*` names
because they belong in those *existing* upstream families. This root claims `Data.Profunctor.Row*` for something the ecosystem
has no home for at all: **row profunctors** — profunctors whose parameters are
row types under `Record` (the product) or `Variant` (the sum).

That is a general theory, not a UI one. It is the strongest candidate here for
extraction into **its own standalone package**, published on its own, with
bambik as merely its first client.

## Why it stands alone

Nothing in this root mentions `PUI`, a carrier, the DOM, or a user — verified
by `grep`: no module here imports `PUI`, `PUI.Web`, `Effect`, or any carrier
type. What this root defines is a general algebra, all of it stated for an
arbitrary profunctor `p`:

- **Four merge classes**, one per shape (written `{>}`, `{>]`, `[>]`,
  `[>}`: the input's opening bracket and the output's closing one),
  each the label-strictified `(M, N)`-monoidal structure for
  `M, N ∈ {×, +}`, symmetric and associative, with a unit, so every shape is a commutative monoid on
  labelled rows. Each has a unit, owning nothing, and a residual operand,
  the wire at one label (`recordToRecordUnit`, `recordToRecordResidual`,
  …): the two diagonal ones have `Category` above them and their units
  are its `identity` placed at the empty rows; the two mixed ones carry
  their units as methods. Every residual operand is the wire, a
  function over `Category`. A shared side is one row variable; an
  owned side is a class of row constraints (`OwnedFieldsOut`,
  `OwnedCasesOut`, `OwnedCasesIn`) — its parts disjoint at compile time
  (`DisjointLabels`), with runtime evidence only where the merge reads
  labels. Each merge has one shared side and one owned side, decided by
  its input: a record input is shared and what is given from it owned
  (`{>}`, `{>]`); a variant input is owned and what is given from
  it shared (`[>]`, `[>}`).
- **Every block is its shape's merge.**
- **The words at one label**: the strengths `focusField` and `focusCase`
  (the field lens and the case prism, written over the diagonal merges, so
  a carrier needs neither `Strong` nor `Choice`), their halves
  `atField`/`toField`/`atCase`/`toCase`, the retention `joined` and the unit
  `untold` of the two mixed shapes.

The same four shapes over a runtime key — the keyed square, one `μ` past the
rows — are a sibling root, [`extras/keyed-profunctor`](../keyed-profunctor/README.md),
which imports from this one only `Data.Profunctor.Row`.

The laws are stated in `Data.Profunctor.Row`'s header. They need a carrier
to be observed, so this root has no `test/` of its own: the repo's
`test/Main.purs` checks them on `PUI Effect` probes and `test/Exhaustive.purs`
checks the merge laws over every event script to a bound, without a DOM.

| Module | Holds |
|---|---|
| `Data.Profunctor.Row` | the algebra: the four merge classes, the constraint vocabulary of their sides (`JoinedCases` and its label list `+` among it), and every word — `focusField`/`focusCase`, the halves `atField`/`toField`/`atCase`/`toCase`, `joined`, `untold` |
| `Data.Profunctor.Row.RecordToRecord` | the `{>}` shape's reading and its block form, `RecordToRecord.do` |
| `Data.Profunctor.Row.VariantToVariant` | the `[>]` shape's reading and its block form |
| `Data.Profunctor.Row.RecordToVariant` | the `{>]` shape's reading and its block form |
| `Data.Profunctor.Row.VariantToRecord` | the `[>}` shape's reading and its block form |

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

This root matters most to a consuming application: **`Data.Profunctor.Row.RecordToRecord`
and its three siblings are what an app imports to write a `.do` merge**, so an
app missing `.spago/bambik/<tag>/extras/*/Data/**/*.purs` in its `sources`
fails on its own first merge, not on some library internal. Spago globs a git
dependency as `.spago/<pkg>/<ver>/src/**/*.purs`, hardcoded, so modules
outside `src/` are otherwise never compiled. See the skill's `bootstrap.md`.
