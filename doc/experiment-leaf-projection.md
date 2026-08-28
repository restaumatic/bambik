# Experiment: the display leaf takes its projection (`text computeStatus`)

**Branch** `research/leaf-projection`, from `main`. **Verdict: rejected —
it works, but only where something else already pins the row; 16 of ~110
modules cannot infer, and the fix is an annotation per stage.** The tree
is left at the obstruction (16 errors, one cause) so it can be re-read.

## The idea

Every output leaf takes the projection of what it shows, read from the
current row:

```purescript
RecordToRecord.do
  text computeFirstName
  staticText " "
  text computeLastName
```

`text :: Union small rest row => ({ | small } -> String) -> PUI Web { | row } {}`.

It is strictly more expressive than what it replaces, and the numbers
were good: **`projection`, `projected` and `forProperty` all collapse
into the argument** — 111 + 18 + 15 = 144 adapter uses deleted, and the
remaining 149 verbatim reads become `text _.item`.

## What the label costs

With the projection supplying the value, `@l` constrains nothing and
renders nothing — `text` uses no `Proxy @l` in its body. So the honest
form drops it, and with it goes L3's per-leaf label: a display leaf no
longer states a business name, it states a function. That is the design's
real price, independent of whether it compiles.

## Where it breaks

`Union small rest row` cannot determine `small` from an accessor: `_.count`
has the open type `{ count :: a | r }`. Inference therefore needs the row
pinned from outside, and it usually is — a concrete design-system ocular
(`headline4`) does it, which is why the MDC2/MDC3 twins compile while
their HTML/Shoelace siblings do not. The 16 failures are exactly the
modules that wrap `text` in a **generic `Ocular`** (`h4`, `span`, `div`)
or in the library's own polymorphic helpers.

Worse, annotating does not localize. Giving the leaf its closed footprint
(`\(r :: { count :: Int }) -> show r.count`) moves the failure to
`shown`'s own `Union read extra row`; annotating the whole stage moves it
to the *next* `shown` in the same block. Two subsumption layers stack and
neither determines the other, so the cost is an annotation **per stage**,
not per leaf.

## Why this is a rejection

The three ways out are each worse than the adapters removed:

- annotate every stage whose ocular is generic (~16 modules, and any new
  demo that reaches for `div`);
- make every ocular concrete, deleting the generic `Ocular` type that
  lets one decorator serve every row;
- give `text` a closed row (`{ | small } -> String` with `small` exact),
  which forbids the multi-field reads (`statusLine`) that motivated it.

And the label loss is a separate, larger cost: L3's claim that every leaf
states its business label is what makes a bambik view readable as a
model. A leaf that states a lambda instead reads as plumbing.

`research/derived-fields` keeps the leaf's label *and* the computed
value: `( body2 $ text @"status" ) # shown # derived { status: statusLine }`
— the field is real, the label is a field of the row, and nothing in the
merge or the oculars has to change. That is the design this experiment
argues for.
