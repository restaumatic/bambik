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
| `Data.Profunctor.Keyed.Structural` | | | `withStructuralEq`/`withStructuralOrd`: the key order the label forms index by, with no instance asked (below) |

Every class is stated for an arbitrary profunctor `p`. The laws are in the
module headers and are value-tested on `PUI Effect` probes in the repo's
`test/Main.purs`; what needs no carrier (the label forms' two halves, the
structural order) is tested in this root's own `test/`
(`Test.Data.Profunctor.Keyed`, `Test.Data.Profunctor.Keyed.Structural`), run
from `test/Main.purs` by `spago test`.

## The structural key order

```purescript
withStructuralEq  :: forall @a r. (Eq a => r) -> r
withStructuralOrd :: forall @a r. (Ord a => r) -> r
```

Each runs a computation that needs `Eq a` or `Ord a` and supplies the
instance itself: two values compare by their **structure**, read through the
ecosystem's `Foreign`, so `a` is never asked for an instance. Plain values are
records, variants, arrays, strings, numbers and booleans; anything else (a
function, a foreign object's prototype) compares by its JavaScript type alone,
so two functions are equal.

**Why (guardrails L18).** A view must compile, and its signatures must be
determined, with every business function a typed hole (`npm run
check-determined`). A label form names the key field (`acted @"id"`) but not
its type, which only a business function fixes, so an `Ord k` there would be
left unsolved in that build; so would the `Eq` of a selector's open variant
under `introduced`. Supplied structurally, the constraint is never asked:

- the label forms of the square (`acted`, `dispatched`, `gathered`,
  `accumulated`, `actedWithin`) and the MDC2/MDC3 `listOf'` index their
  elements in a `Map` by the key field;
- `PUI.introduced` keeps the user's edit unless the initial value really
  changed (`keepingEdits`), by the structural equality.

The keyed square is its main client, hence its place here; nothing in it
mentions a key, a row or a profunctor, and it keeps no JavaScript.

**Laws**, for plain `x` and `y` of one type with lawful instances:

```
withStructuralEq @a (x == y) = (x == y)                 -- agreement
withStructuralOrd @a (compare x x) = EQ                 -- reflexivity
withStructuralOrd @a (compare x y) = EQ  iff  withStructuralEq @a (x == y)
```

The order is total and consistent with the equality, but otherwise arbitrary
(it compares rendered keys), which is all a `Map` index needs. Record fields
are read in sorted label order, so two records equal as values are equal here
whatever order built them.

## What it stands on

Nothing here mentions `PUI`, a carrier or the DOM: the primitives are stated
over `Tuple` and `Array` alone, and the label forms are `dimap`s over them that
read and write one field of a record. Its imports are:

- [`extras/row-profunctor`](../row-profunctor)'s two diagonal merge classes
  (`Data.Profunctor.Row`),
  for the stored forms that keep what they were fed: the strength is the merge
  beside the wire (`focusField` for `actedAt`, `focusCase` for `dispatchedOn`,
  the record merge for `actedOf` and `actedWithin`);
- the ecosystem's `profunctor`, `record`, `variant` and `ordered-collections`
  (the `Map` by which `actedWithin` writes rows back), and for the structural
  order `foreign`, `foreign-object`, `arrays`, `strings` and `unsafe-coerce`.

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
