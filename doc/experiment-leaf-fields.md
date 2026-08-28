# Experiment: `text @"firstName" computeFirstName` — the leaf appends its field

**Branch** `research/leaf-fields`, from `main`. The syntax you asked for:
the leaf keeps its business label **and** takes the projection computing
what it shows, and the computed value joins the row as a real field.

**Verdict: the design is sound and mostly works — 16 of 136 view modules
fail, and the cause is a genuine semantic collision, not an inference
limit.** The tree is left at the obstruction so the finding can be re-read.

## What was built

```purescript
text
  :: forall @l small rest row out
   . IsSymbol l => Union small rest row => Cons l String () out
  => ({ | small } -> String) -> PUI Web { | row } { | out }
```

The leaf renders `f row` and **emits `{ l = that value }`**. `shown` was
widened (`Union c row out`) to merge a content's emitted fields into the
released row, so the value is readable by name downstream.

This solved the blocker that killed `research/derived-leaves`: there the
leaf's output row was *inferred*, so the ×→× merge could not build its
`MergeableRecords` evidence. Here the label is written at the leaf, so
the output row is **concrete by construction** and the merges are happy.
All 311 demo sites converted; `projection` (111), `projected` (18) and
`forProperty` (15) all collapse into the argument.

## Where it breaks: the label is a field name, and names collide

`text @"selected" (selectedName <<< _.selected)` in cells emits
`selected :: String` — but the model already has
`selected :: [ picked :: { name :: String }, none :: {} ]`. Same name,
different type, and the row cannot hold both. The leaf's label was
previously *local* to the leaf's own closed singleton row; making it a
field of the shared row makes every label globally significant.

The scale of the clash, measured rather than guessed: **29 view modules
reuse a `text` label within one module (104 uses)** — weather reads
`report` five times, inbox reads `sender`/`subject` per row and again in
the detail pane, scoreboard reads `team`/`points` in both list and
summary. Under this design each repeat is either the same field emitted
twice (which `Cons` rejects as a duplicate) or a collision.

The 16 failures are the modules where a label collides with a differently
typed model field or with a sibling leaf.

## What it would take

- Rename every colliding label so that no two leaves in a stage, and no
  leaf and model field, share a name — turning labels from *copy the
  reader sees* into *identifiers the compiler needs unique*, which is
  what L3 spent `humanizeLabel`'s deletion getting away from; or
- have the leaf emit under a *namespaced* label (`shown.selected`),
  which reintroduces the wire name the design set out to remove; or
- let later fields shadow earlier ones (drop `Cons`'s `Lacks`), which
  silently changes a display's type depending on leaf order.

## The narrower design that keeps the win

`research/derived-fields` puts the same computed field on the **stage**:

```purescript
( body2 $ text @"status" ) # shown # derived { status: statusLine }
```

The label is a real field of the row (L3 satisfied), the value is
computed once and readable by name, nothing collides because the field is
declared once per stage rather than once per leaf, and the merge and the
oculars are untouched. It is green across the full stack.

## Follow-up: keeping `Ocular` shape-preserving (decision: it must stay `p i o -> p i o`)

With that fixed, the design closes a triangle — all three cannot hold:

1. `Ocular p = forall a b. Optic p a b a b` (shape-preserving, by decision)
2. `text @l f` emits `l` into the row (the requested API)
3. `f`'s footprint is inferred, so one writes `_.count` rather than an annotation

- **1 + 2** forces the leaf to be `{}`-output, so the projection's footprint
  is an open `Union small rest row` — which cannot be solved from `_.count`
  (`{ count :: a | r }`). Measured: 16 modules fail with `Union`/`Nub`
  ambiguity. Breaks 3.
- **2 + 3** makes the leaf shape-changing (`row → { l }`), which no `Ocular`
  can wrap: `h4 (text @l f)` is rejected while `headline4 w = h4 w # cl "…"`
  is accepted only because being written applied lets its rows instantiate
  per call. Breaks 1.
- **1 + 3** is a `{}`-output leaf that emits nothing. Breaks 2.

The remaining corner — give up subsumption, let the projection read the
**whole** row exactly (`({ | row } -> String)`, nothing to infer) — was
tested and is worse: **30 modules**, because a shared helper like
`show <<< _.count` must then typecheck at every distinct model row.

Renaming the colliding labels (`formattedCount`, `labelText`,
`readoutText`, `problemLine`) does work and is worth keeping as an idiom,
but it does not rescue the design: the collision was never the binding
constraint, the `Ocular` shape was.

**Conclusion.** With `Ocular` shape-preserving, a display leaf cannot both
render and contribute a field. The two jobs split at the **stage**, which
is `derived`:

```purescript
( h4 (text @"formattedCount") ) # shown # derived { formattedCount: show <<< _.count }
```

The leaf reads a field by name (L3 satisfied, `{}`-output, ocular-safe);
the stage declares the field once, outside every ocular, where its row is
concrete. That is `research/derived-fields`, green across the full stack.
