# extras/keyed-profunctor — the keyed square

**A sibling of [`extras/row-profunctor`](../row-profunctor/README.md), not a
part of it.** That root holds profunctors over *rows* — labelled products and
sums whose labels the compiler knows. This one holds the same four shapes
over a **runtime key**: collections, whose members are known only when the
data arrives. Rows are the finitary, `μ`-free fragment of the container
grammar and `Array = μ x. 1 + a × x` is one `μ` later, so the keyed square
stands beside the row shapes rather than under them.

## What it defines

One class per shape, each its strength's analogue over a key — a minimal
**unary** carrier primitive of the one formula `p a b -> p (⊗ₖ a) (⊕ₖ b)`,
where the `×`-power over the keys is the keyed array and the `+`-power one
keyed entity:

| Module | Shape | Strength | Holds |
|---|---|---|---|
| `Data.Profunctor.Keyed` | | | the floor: the formula, what each side's tensor decides, the key discipline, the three forms, and the label forms' two halves `keyed @l`/`keyRestored @l` |
| `Data.Profunctor.Keyed.Acting` | `× → ×` | `Strong` | `class Acting`/`acting`, `acted @l`, `actedOf @l proj`, `actedAt @l @t`, `actedWithin @l @t select` (a filter, sort or pick of a stored array, each row written back by its key) |
| `Data.Profunctor.Keyed.Dispatching` | `+ → +` | `Choice` | `class Dispatching`/`dispatching`, `dispatched @l`, `dispatchedOf @l proj`, `dispatchedOn @l @c` |
| `Data.Profunctor.Keyed.Gathering` | `× → +` | `Resolving` | `class Gathering`/`gathering`, `gathered @l`, `gatheredOf @l proj`, `gatheredAt @l @t` |
| `Data.Profunctor.Keyed.Accumulating` | `+ → ×` | `Retaining` | `class Accumulating`/`accumulating`, `accumulated @l`, `accumulatedOf @l proj`, `accumulatedOn @l @c` |

Every class is stated for an arbitrary profunctor `p`. The laws are in the
module headers and are value-tested on `PUI Effect` probes in the repo's
`test/Main.purs`; the label forms' two halves, which need no carrier, are
tested in this root's own `test/` (`Test.Data.Profunctor.Keyed`).

## What it stands on

Nothing here mentions `PUI`, a carrier or the DOM: the primitives are stated
over `Tuple` and `Array` alone, and the label forms are `dimap`s over them that
read and write one field of a record. Its imports are:

- [`extras/structural`](../structural), for the structural `Ord` the label
  forms supply for a key, so no instance is asked of its type;
- [`extras/row-profunctor`](../row-profunctor)'s two diagonal merge classes
  (`Data.Profunctor.Row`),
  for the stored forms that keep what they were fed: the strength is the merge
  beside the wire (`focusField` for `actedAt`, `focusCase` for `dispatchedOn`,
  the record merge for `actedOf` and `actedWithin`);
- the ecosystem's `profunctor`, `record`, `variant` and `ordered-collections`
  (the `Map` by which `actedWithin` writes rows back).

The carrier instances stay behind, as the merge instances do: `PUI` holds
`class Hosting`, the shared keyed reconciler and the four generic instances,
`PUI.Web` the DOM placement.

## Building

Covered by the single glob `extras/**/*.purs` in the repo's `spago.dhall`,
tests included. An application consuming bambik as a spago git package adds
`.spago/bambik/<tag>/extras/*/Data/**/*.purs` to its own `sources`, which
leaves this root's `test/` out — spago globs a git dependency as
`.spago/<pkg>/<ver>/src/**/*.purs`, hardcoded, so modules outside `src/` are
otherwise never compiled. See the skill's `bootstrap.md`.
