# Experiment: the display leaf as a producer (`text @l # derived f`)

**Branch** `research/derived-leaves`, from `main`. **Verdict: rejected —
the design is obstructed by the ×→× merge's owned-output contract, not by
its encoding.** The tree is left at the point the obstruction becomes
visible (6 compile errors, all one cause) so the finding can be re-read.

## The idea

Every output leaf introduces the field it shows into the row, computed
from the current row:

```purescript
RecordToRecord.do
  text @"firstName" # derived computeFirstName
  staticText " "
  text @"lastName"  # derived computeLastName
```

Then a leaf's label is always a field of the row (L3 honestly satisfied —
today `text @"status" # projected statusLine` names a wire nobody reads),
the value is visible to later stages by name, and `projected` disappears.

## What was built

- `PUI.derived :: ({ | small } -> b) -> PUI m { | cr } { | o } -> PUI m { | r } { | out }`
  — feeds the leaf `{ l: f row }` and emits that field joined with the
  leaf's own output. Carrier-level: the field is released at feed time,
  after the leaf is fed, independent of whether the leaf ever emits.
  Output row determined by `Cons l b o out` (which has the fundep
  `l b o -> out`); an earlier `Union cr o out` was unsolvable.
- `shown` widened to `PUI Web { | read } { | c } -> PUI Web { | row } { | out }`
  with `Union c row out`, so the fields a content's leaves introduce join
  the released row.
- `mvu` widened to `Union model extra big`, forgetting derived fields at
  the loop, so nothing computed is ever stored.
- All 19 `projected` demo sites converted to `# derived`.

## Where it breaks

Two sites in six, one cause each:

1. **A derived leaf inside a `RecordToRecord.do` merge** (timer ×4,
   loan-calculator). The ×→× merge's output side is *owned*:
   `OwnedRecordOutputs` ⊃ `MergeableRecords` ⊃ `RowToList o1 o1l` — each
   operand's output row must be **concrete** to produce the runtime
   exactness evidence (`exactRow` trims each contribution before the
   left-biased union). A derived leaf's output row is only known once
   inference has solved the whole merge, so the evidence cannot be
   produced. Confirmed by experiment: annotating one operand with its full
   explicit row makes that site compile.
2. **`confirmed cfg content = simpleDialog cfg (shown content)`** (MDC2,
   MDC3). `confirmed` passes an *abstract* content row, so `c` is rigid
   and `Union c row out` can never be discharged.

## Why this is a rejection, not a bug

The merge is the algebra's one genuine per-carrier primitive, and its
output side is owned *by design*: one producer per field, disjointness
checked, contributions trimmed to their declared rows at runtime. A leaf
that introduces a field decided by inference is exactly what that
contract forbids. Making it work would mean either

- annotating every derived operand with its full row (the experiment's
  workaround — it defeats the purpose, since the point was to write
  *less* than `projected`), or
- weakening the record-merge output side from owned to inclusive, which
  would delete the exactness guarantee that keeps a stale sibling field
  from shadowing a genuine contribution, or
- making the merge's evidence lazy in the operand rows — not expressible
  with `RowToList`'s fundep.

L3 is satisfied a different way by the sibling experiment
(`research/derived-fields`): `derived { l: f, … }` on the **stage**
rather than the leaf, which needs no per-operand output row and leaves
the merge's contract untouched.
