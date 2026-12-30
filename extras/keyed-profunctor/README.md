# extras/keyed-profunctor — the keyed square

**A sibling of [`extras/row-profunctor`](../row-profunctor/README.md), not a
part of it.** That package holds profunctors over *rows* — labelled products and
sums whose labels are fixed at compile time. This one holds the same four
shapes over a **runtime key**: collections, whose members are fixed only
when the data arrives. Rows are the finitary, `μ`-free fragment of the container
grammar and `Array = μ x. 1 + a × x` is one `μ` later, so the keyed square
stands beside the row shapes rather than under them.

Four classes, one per shape, each the strength's analogue over a key — each
a minimal unary class primitive of the formula `p a b -> p (⊗ₖ a) (⊕ₖ b)`.
Their formula, each member's three forms (bare, at rows, over a function), the key discipline and the
structural key order are in the module headers under
[`Data/Profunctor/Keyed/`](Data/Profunctor/Keyed/). The laws are tested in `test/Main.purs` on `PUI` over the tests' own
host, which places nothing (`Test.Observing`); what needs no `PUI` (the
halves of the label forms, the structural order) is tested in this package's
own `test/`, run from `test/Main.purs` by `spago test`.

## What it stands on

Nothing here imports `PUI`: the primitives are stated
over `Tuple` and `Array` alone, and the label forms are `dimap`s over them that
read and write one field of a record. Its imports are:

- [`extras/row-profunctor`](../row-profunctor)'s two diagonal merge classes
  (`Data.Profunctor.Row`),
  for the forms at rows that keep what they were fed: the strength is the merge
  beside `identity` (`focusField` for `focusArrayField`, `focusCase` for `focusItemCase`,
  the record merge for `focusArrayOf`, `focusArrayWithin` and `focusItemOf`, and
  for `atArrayOf` and `atArrayField`, which then put the row into the case,
  `Data.Variant.Distribute`'s `distribute`);
- the ecosystem's `profunctor`, `record`, `variant` and `ordered-collections`
  (the `Map` by which `focusArrayWithin` writes rows back), and for the structural
  order `foreign`, `foreign-object`, `arrays`, `strings` and `unsafe-coerce`.

The `PUI` instances stay behind, as the merge instances do: `PUI` holds
`class Hosting`, the shared keyed reconciler and the four generic instances,
`PUI.Web` the placement in its host.

## Building

Covered by the single glob `extras/**/*.purs` in the repo's `spago.dhall`,
tests included. An application consuming bambik as a spago git package adds
`.spago/bambik/<tag>/extras/*/Data/**/*.purs` to its own `sources`, which
leaves this package's `test/` out — spago globs a git dependency as
`.spago/<pkg>/<ver>/src/**/*.purs`, hardcoded, so modules outside `src/` are
otherwise never compiled. See [the skill's `bootstrap.md`](../../.claude/skills/developing-bambik-apps/bootstrap.md).
