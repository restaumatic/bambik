-- | The algebra of **row profunctors**: profunctors whose two sides are
-- | records or variants over rows, combined by one merge per shape.
-- |
-- |   1. A row profunctor has a record or a variant on each side, and each
-- |      of the four combinations is a shape, named by its class.
-- |   2. Each shape's class is one merge, `p i1 o1 -> p i2 o2 -> p i o`,
-- |      with one side shared and one owned, decided by its input alone.
-- |   3. A merge fed a record has its shape's tensor type, up to copying
-- |      the record; a merge fed a variant is the copairing.
-- |   4. Every merge has a unit that owns nothing, and with it the merge is
-- |      a commutative monoid.
-- |   5. Every merge has a residual operand, the wire at the one label
-- |      `rest`; beside it a component is its shape's strength, at every
-- |      shape but `+→×`.
-- |   6. Every co-strength retracts its strength exactly, seeded where the
-- |      loop is dead unprimed.
-- |   7. At one label a record and a variant are both their payload, and
-- |      the single-label grid uses that three ways.
-- |   8. `joined` and `unshown` each specialise one shape.
-- |   9. A stage is typed at one row, so no word narrows its input or
-- |      widens its output.
-- |  10. Along a diagonal, composition refines a row and a merge
-- |      re-presents it.
-- |  11. The six laws are read off the shapes alone: two bind components,
-- |      four bind merges.
-- |  12. A merge's signature is its two sides' classes, and the rest of the
-- |      constraint vocabulary is evidence for them.
-- |
-- | ## Shapes
-- |
-- | **A row profunctor has a record or a variant on each side, and each of
-- | the four combinations is a shape, named by its class.**
-- |
-- | A `Record` (`{|a}`) holds every label at once: **knowledge**. A
-- | `Variant` (`[|a]`) holds one: an **event**. Each shape is a class here
-- | and a module beside it holding its reading and its qualified-`do`
-- | block.
-- |
-- | ```
-- | shape             type         strength     unit                  residual operand
-- | ----------------  -----------  -----------  --------------------  ------------------------
-- | RecordToRecord    p {|a} {|b}  Strong       recordToRecordUnit    recordToRecordResidual
-- | VariantToVariant  p [|a] [|b]  Choice       variantToVariantUnit  variantToVariantResidual
-- | RecordToVariant   p {|a} [|b]  Resolving *  recordToVariantUnit   recordToVariantResidual
-- | VariantToRecord   p [|a] {|b}  Retaining *  variantToRecordUnit   variantToRecordResidual
-- | ```
-- |
-- | `*` marks a coined strength. The first two shapes are the
-- | **diagonals**, `×→×` and `+→+`; the last two are **mixed**, `×→+` and
-- | `+→×`.
-- |
-- | ## The merge
-- |
-- | **Each shape's class is one merge, `p i1 o1 -> p i2 o2 -> p i o`,
-- | with one side shared and one owned, decided by its input alone.**
-- |
-- | A record is copied, so a record input is shared: every operand is fed
-- | and every operand answers, so each gives a part of the output, and the
-- | output is owned. A case has one handler, so a variant input is owned:
-- | one operand is fed and one answers, so what it gives is the whole
-- | output, and the output is shared.
-- |
-- | ```
-- | shape  merge             input   output
-- | -----  ----------------  ------  ------
-- | ×→×    recordToRecord    shared  owned
-- | ×→+    recordToVariant   shared  owned
-- | +→+    variantToVariant  owned   shared
-- | +→×    variantToRecord   owned   shared
-- | ```
-- |
-- | One block adds a constraint under a free map: `summed` is the `+→+`
-- | merge with its outputs owned too.
-- |
-- | ## The tensor law
-- |
-- | **A merge fed a record has its shape's tensor type, the strength's
-- | type with a second component where the bystander stood, up to copying
-- | the record; a merge fed a variant is the copairing.**
-- |
-- | ```
-- | shape  strength   p a b ->           merge of p a b and p c d
-- | -----  ---------  -----------------  ----------------------------
-- | ×→×    Strong     p (a × c) (b × c)  p (a × c) (b × d)
-- | ×→+    Resolving  p (a × c) (b + c)  p (a × c) (b + d)
-- | +→+    Choice     p (a + c) (b + c)  p (a + c) b, where b = d
-- | +→×    Retaining  p (a + c) (b × c)  p (a + c) b, where b = d
-- | ```
-- |
-- | The free map `a → a × a` is why a record input may be shared; the
-- | free map `b + b → b`, at a variant or a record `b` alike, is why the
-- | output of a merge fed a variant is. At `×→+` **time** decides which
-- | operand answers. At `+→×` nothing is remembered: the operand fed
-- | releases the whole row, so the merge is not the tensor `b × d`, and
-- | the **memory** that would supply the fields not fed is no merge's.
-- |
-- | ## The unit
-- |
-- | **Every merge has a unit that owns nothing, and with it the merge is a
-- | commutative monoid.**
-- |
-- | `merge f unit ≈ f`. The unit's type is read off the merge's sides:
-- | polymorphic where shared, empty where owned. On the diagonals it is
-- | `identity` at the empty row; the mixed classes carry it as a method,
-- | since no function maps `{}` into `[]`.
-- |
-- | ## The residual operand
-- |
-- | **Every merge has a residual operand, the wire at the one label
-- | `rest`; beside it a component is its shape's strength, at every shape
-- | but `+→×`.**
-- |
-- | At one label a record and a variant are both their payload,
-- | `[ rest :: c ] ≅ c ≅ { rest :: c }`, so the wire is a residual operand
-- | at every shape. `merge f residual` is `first f`, `left f` and
-- | `resolve f` in turn. At `+→×` the residual is the wire from the
-- | one-case row holding the whole record, and beside it a component
-- | answers its own cases and lets a row it is told pass: a conclusion,
-- | not `retain f`, whose pair of a release and a state last told needs
-- | memory the merge does not have. A carrier gives `retain` its own
-- | body.
-- |
-- | ## Co-strengths
-- |
-- | **Every co-strength retracts its strength exactly, seeded where the
-- | loop is dead unprimed.**
-- |
-- | Only `unleft (left g) ≈ g` holds raw. A loop through a record waits
-- | for knowledge, so the other three retract seeded:
-- | `coresolve (resolve g >>> seeded (Right c0)) ≈ g`.
-- |
-- | ## The single-label grid
-- |
-- | **At one label a record and a variant are both their payload, and the
-- | grid uses that three ways: on both sides with the rest threaded, on
-- | the input side, on the output side.**
-- |
-- | ```
-- |           both sides, rest threaded  input side  output side
-- | --------  -------------------------  ----------  -----------
-- | records   focusField                 atField     toField
-- | variants  focusCase                  atCase      toCase
-- | ```
-- |
-- | A focus is the diagonal merge beside the residual operand. At the
-- | closed singleton it is its two halves: `focusField @l ≈ toField @l <<<
-- | atField @l`, and likewise over cases.
-- |
-- | ## The other words
-- |
-- | **`joined` and `unshown` each specialise one shape.**
-- |
-- | `joined @l` is the record strength at `×→+`: each occurrence of `l`
-- | leaves as `{ event, model }`. `unshown @l` is the `+→×` unit owning
-- | case `l`.
-- |
-- | ## What is deliberately not here
-- |
-- | **A stage is typed at one row, so no word narrows its input or widens
-- | its output.**
-- |
-- | So a mixed strength, a co-strength and a coercion have no row form: a
-- | sub-row the stage should see is nested in its row, and state a loop
-- | would hide is a field of it.
-- |
-- | ## Definiteness
-- |
-- | **Along a diagonal, composition refines a row and a merge re-presents
-- | it.**
-- |
-- | A record is more definite with more fields, a variant with fewer
-- | cases. A block beside the residual operand raises definiteness; a bare
-- | merge states a new row in terms of the old.
-- |
-- | ## The laws
-- |
-- | **The six laws are read off the shapes alone, a record being knowledge
-- | and a variant an event: two bind components, four bind merges.**
-- |
-- | A **script** interleaves feeds (at a record input), occurrences (at a
-- | variant input) and inner firings; a **step** is one feed's synchronous
-- | cascade. `≈` is equal boundary emissions under every script, up to
-- | stutter on a record channel; `⊑` is "emits a subsequence of".
-- |
-- |   1. **Repetition.** `feed x ; feed x ≈ feed x`.
-- |   2. **Answer.** Every `feed x` is answered within its step by one
-- |      whole row.
-- |   3. **Symmetry and associativity**, with `merge w unit ≈ w`.
-- |   4. **Projection.** Each operand is fed exactly its part of the
-- |      merge's input, and counts only at its own labels.
-- |   5. **Preservation.** A merge of operands keeping 1 and 2 keeps them.
-- |   6. **Monotonicity.** `w1 ⊑ w1'` implies `merge w1 w2 ⊑ merge w1' w2`.
-- |
-- | ```
-- |                 ×→×               ×→+             +→+         +→×
-- | --------------  ----------------  --------------  ----------  ----------
-- | 1 repetition    owed              nothing owed    —           —
-- | 2 answer        a row, once       nothing owed    —           —
-- | 3 symmetry,     the same at every shape
-- |   associativity
-- | 4 projection    whole row         whole row       own cases   own cases
-- | 5 preservation  of 1 and 2        of arming       vacuous     vacuous
-- | 6 monotonicity  the same at every shape
-- | ```
-- |
-- | Arming, a `×→+` component firing only on a cause outside its input, is a
-- | component's own protocol, not a law. Each shape module reads the laws
-- | in full.
-- |
-- | ## The constraint vocabulary
-- |
-- | **A merge's signature is its two sides' classes, and the rest of the
-- | constraint vocabulary is evidence for them.**
-- |
-- | The side classes are `SharedRecordInputs`, `OwnedRecordOutputs`,
-- | `OwnedVariantOutputs`, `OwnedVariantInputs`, `SharedVariantOutputs`
-- | and `SharedRecordOutputs`.
-- | Beneath them, `ExclusiveRows`, `DispatchableVariants`,
-- | `MergeableRecords`, `RowLabels` and the duplicate-label detectors
-- | supply disjointness and runtime evidence.
module Data.Profunctor.Row
  ( class ExclusiveRows
  , class DispatchableVariants
  , class MergeableRecords
  , class FieldNames
  , class OwnedVariantInputs
  , class SharedRecordInputs
  , class SharedVariantOutputs
  , class SharedRecordOutputs
  , class OwnedRecordOutputs
  , class OwnedVariantOutputs
  , class DisjointLabels
  , class LabelsDoc
  , class LabelAbsent
  , class LabelAbsentK
  , class NoDuplicateLabels
  , class NoDuplicateLabelsK
  , class RowLabels
  , exactRow
  , fieldNames
  , rowLabels
  , class RecordToRecord
  , recordToRecord
  , recordToRecordUnit
  , recordToRecordResidual
  , class RecordToVariant
  , recordToVariant
  , recordToVariantUnit
  , recordToVariantResidual
  , summed
  , class VariantToVariant
  , variantToVariant
  , variantToVariantUnit
  , variantToVariantResidual
  , class VariantToRecord
  , variantToRecord
  , variantToRecordUnit
  , variantToRecordResidual
  , atField
  , toField
  , atCase
  , toCase
  , focusField
  , focusCase
  , joined
  , unshown
  , class JoinedCases
  , Or
  , type (+)
  )
  where

import Prelude (class Category, const, identity, ($), (<<<), (<>))

import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (case_, inj, match, on)
import Data.Variant.Internal (class VariantTags, VariantRep(..))
import Prim.Ordering (Ordering, LT, EQ, GT)
import Prim.Row (class Cons, class Lacks, class Nub, class Union) as Row
import Prim.RowList (class RowToList, RowList)
import Prim.RowList (Cons, Nil) as RL
import Prim.Symbol (class Append, class Compare) as Symbol
import Prim.TypeError (class Fail, Above, Beside, Text)
import Record (get, insert, set) as Record
import Record.Builder (Builder)
import Record.Builder (buildFromScratch, insert) as Builder
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

-- =====================================================================
-- Row-constraint vocabulary
-- =====================================================================

-- r1 and r2 are disjoint; their union is r.
class ExclusiveRows :: forall k. Row k -> Row k -> Row k -> Constraint
class
  ( Row.Union r1 r2 r
  , Row.Union r2 r1 r
  ) <= ExclusiveRows r1 r2 r

instance
  ( Row.Union r1 r2 r
  , Row.Union r2 r1 r
  ) => ExclusiveRows r1 r2 r

-- Variants r1 and r2 carry runtime tag info for dispatch.
-- Witness lists: r1l = RowToList r1, r2l = RowToList r2.
class DispatchableVariants :: forall k1 k2. Row k1 -> Row k2 -> RowList k1 -> RowList k2 -> Constraint
class
  ( RowToList r1 r1l
  , VariantTags r1l
  , RowToList r2 r2l
  , VariantTags r2l
  ) <= DispatchableVariants r1 r2 r1l r2l

instance
  ( RowToList r1 r1l
  , VariantTags r1l
  , RowToList r2 r2l
  , VariantTags r2l
  ) => DispatchableVariants r1 r2 r1l r2l

-- =====================================================================
-- Runtime exactness
-- =====================================================================

-- | Rebuild a record field-by-field so its **runtime** shape is exactly its
-- | row — no more, no less. A record's type never guarantees its runtime
-- | object carries only the declared labels: a shared record input is one
-- | row every operand is fed whole, so a UI component that echoes or
-- | lens-rebuilds its input emits an object runtime-carrying every field of
-- | the *merged* row while typed at its own slice. The gated merge uses `exactRow` to trim each
-- | operand's emission to its declared output row before the left-biased
-- | `Record.union`, so stale runtime copies of *sibling* fields can never
-- | shadow the siblings' genuine contributions.
exactRow :: forall r rl. RowToList r rl => FieldNames rl r r => { | r } -> { | r }
exactRow r = Builder.buildFromScratch (fieldNames (Proxy @rl) r)

-- | Rows o1 and o2 carry runtime rebuild evidence for the gated merge's
-- | exactness trim (`exactRow`). Witness lists: o1l = RowToList o1,
-- | o2l = RowToList o2 — the `DispatchableVariants` pattern, so the merge
-- | instances can discharge `exactRow`'s constraints from the givens'
-- | superclasses.
class MergeableRecords :: Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( RowToList o1 o1l
  , FieldNames o1l o1 o1
  , RowLabels o1l
  , RowToList o2 o2l
  , FieldNames o2l o2 o2
  , RowLabels o2l
  ) <= MergeableRecords o1 o2 o1l o2l

instance
  ( RowToList o1 o1l
  , FieldNames o1l o1 o1
  , RowLabels o1l
  , RowToList o2 o2l
  , FieldNames o2l o2 o2
  , RowLabels o2l
  ) => MergeableRecords o1 o2 o1l o2l

-- | `RowList`-indexed worker for `exactRow`: copies exactly the listed
-- | labels out of `from` into a freshly built record.
class FieldNames :: RowList Type -> Row Type -> Row Type -> Constraint
class FieldNames rl from to | rl -> to where
  fieldNames :: Proxy rl -> { | from } -> Builder {} { | to }

instance FieldNames RL.Nil from () where
  fieldNames _ _ = identity

instance
  ( IsSymbol l
  , Row.Cons l a fromRest from
  , Row.Cons l a toRest to
  , Row.Lacks l toRest
  , FieldNames rl from toRest
  ) => FieldNames (RL.Cons l a rl) from to where
  fieldNames _ r = Builder.insert (Proxy @l) (Record.get (Proxy @l) r) <<< fieldNames (Proxy @rl) r

-- | Reify a `RowList`'s labels as runtime strings — the evidence the gated
-- | merges' **starvation diagnostics** use to *name* the fields a gate is
-- | still waiting for (the compile-time sibling of `FieldNames`, which
-- | copies the fields' values).
class RowLabels :: forall k. RowList k -> Constraint
class RowLabels rl where
  rowLabels :: Proxy rl -> Array String

instance RowLabels RL.Nil where
  rowLabels _ = []

instance (IsSymbol l, RowLabels rest) => RowLabels (RL.Cons l a rest) where
  rowLabels _ = [ reflectSymbol (Proxy @l) ] <> rowLabels (Proxy @rest)

-- =====================================================================
-- Custom diagnostics
-- =====================================================================
--
-- A duplicated label on an owned merge side otherwise dies deep inside the
-- exactness evidence as an anonymous `Lacks` failure. This detector
-- walks both label lists and, on the first shared
-- label, fails with a message that *names* it — and, so the offending
-- operand can be found at a glance, renders **both operands' full label
-- sets** into the error via `LabelsDoc`.

-- | Render a `RowList`'s labels as one type-level `Symbol` — `"a, b, c"` —
-- | for use inside `Fail` messages (the `Text`-level sibling of
-- | `RowLabels`).
class LabelsDoc :: forall k. RowList k -> Symbol -> Constraint
class LabelsDoc rl s | rl -> s

instance LabelsDoc RL.Nil ""
else instance LabelsDoc (RL.Cons l a RL.Nil) l
else instance (LabelsDoc rest s, Symbol.Append ", " s s', Symbol.Append l s' out) => LabelsDoc (RL.Cons l a rest) out

-- The walker threads the *original* two lists alongside (callers pass the
-- lists twice: `DisjointLabels l1 l2 l1 l2`), so the failure instance can
-- render both operands' complete label sets.
class DisjointLabels :: forall k1 k2. RowList k1 -> RowList k2 -> RowList k1 -> RowList k2 -> Constraint
class DisjointLabels walk l2 own other

instance DisjointLabels RL.Nil l2 own other
instance (LabelAbsent l l2 own other, DisjointLabels rest l2 own other) => DisjointLabels (RL.Cons l a rest) l2 own other

class LabelAbsent :: forall k1 k2. Symbol -> RowList k2 -> RowList k1 -> RowList k2 -> Constraint
class LabelAbsent l rl own other

instance LabelAbsent l RL.Nil own other
instance (Symbol.Compare l l' ord, LabelAbsentK ord l rest own other) => LabelAbsent l (RL.Cons l' a rest) own other

class LabelAbsentK :: forall k1 k2. Ordering -> Symbol -> RowList k2 -> RowList k1 -> RowList k2 -> Constraint
class LabelAbsentK ord l rest own other

instance
  ( LabelsDoc own ownDoc
  , LabelsDoc other otherDoc
  , Fail
      ( Above
          (Beside (Beside (Text "Two merge operands own the label \"") (Text l)) (Text "\"."))
          (Above
            (Beside (Beside (Beside (Beside (Text "One operand owns { ") (Text ownDoc)) (Text " }, the other { ")) (Text otherDoc)) (Text " }."))
            (Above
              (Text "On an owned merge side each label belongs to exactly one operand: every record-output field has ONE producer, every variant-input case has ONE handler, every emitted case has ONE emitter.")
              (Text "Look for the label written twice in this `do` block.")))
      )
  ) => LabelAbsentK EQ l rest own other
instance LabelAbsent l rest own other => LabelAbsentK LT l rest own other
instance LabelAbsent l rest own other => LabelAbsentK GT l rest own other

-- The same defect can also surface *within* one operand's inferred row:
-- unification can build a single row carrying a label twice (e.g. the tail
-- of a `do` block against a pinned total row). `RowToList` sorts, so
-- duplicates are adjacent — one pass catches them; the original list rides
-- along (callers pass the list twice: `NoDuplicateLabels rl rl`) so the
-- failure names the whole row.

class NoDuplicateLabels :: forall k. RowList k -> RowList k -> Constraint
class NoDuplicateLabels walk orig

instance NoDuplicateLabels RL.Nil orig
else instance NoDuplicateLabels (RL.Cons l a RL.Nil) orig
else instance (Symbol.Compare l l' ord, NoDuplicateLabelsK ord l (RL.Cons l' b rest) orig) => NoDuplicateLabels (RL.Cons l a (RL.Cons l' b rest)) orig

class NoDuplicateLabelsK :: forall k. Ordering -> Symbol -> RowList k -> RowList k -> Constraint
class NoDuplicateLabelsK ord l rest orig

instance
  ( LabelsDoc orig origDoc
  , Fail
      ( Above
          (Beside (Beside (Text "A merge operand's row owns the label \"") (Text l)) (Text "\" twice."))
          (Above
            (Beside (Beside (Text "The row is { ") (Text origDoc)) (Text " }."))
            (Above
              (Text "On an owned merge side each label belongs to exactly one operand: every record-output field has ONE producer, every variant-input case has ONE handler, every emitted case has ONE emitter.")
              (Text "Look for the label written twice in this `do` block.")))
      )
  ) => NoDuplicateLabelsK EQ l rest orig
instance NoDuplicateLabels rest orig => NoDuplicateLabelsK LT l rest orig
instance NoDuplicateLabels rest orig => NoDuplicateLabelsK GT l rest orig

-- =====================================================================
-- The merge sides: one class per side
-- =====================================================================

-- | A merge's **shared record-input side**: the three rows are one. Every
-- | operand is fed the merge's whole row — the copy, which is free — and
-- | the functional dependencies are what type an operand written at an
-- | open row: knowing any one of the three fixes the others.
class SharedRecordInputs :: Row Type -> Row Type -> Row Type -> Constraint
class SharedRecordInputs i1 i2 i | i1 -> i2 i, i2 -> i1 i, i -> i1 i2

instance SharedRecordInputs i i i

-- | A merge's **shared variant-output side**: the three rows are one.
-- | Every operand is typed at the merge's whole row and may emit any of
-- | its cases — the collapse, which is free.
class SharedVariantOutputs :: Row Type -> Row Type -> Row Type -> Constraint
class SharedVariantOutputs o1 o2 o | o1 -> o2 o, o2 -> o1 o, o -> o1 o2

instance SharedVariantOutputs o o o

-- | A merge's **shared record-output side**: the three rows are one. One
-- | operand is fed at a time, and what it releases is the merge's whole
-- | row.
class SharedRecordOutputs :: Row Type -> Row Type -> Row Type -> Constraint
class SharedRecordOutputs o1 o2 o | o1 -> o2 o, o2 -> o1 o, o -> o1 o2

instance SharedRecordOutputs o o o

-- | A merge's **variant-input side**: every case has exactly one handler
-- | (disjoint rows), and routing a value to its handler is label-driven —
-- | `DispatchableVariants` supplies the runtime tags `contract` compares.
class OwnedVariantInputs :: Row Type -> Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( NoDuplicateLabels i1l i1l
  , NoDuplicateLabels i2l i2l
  , DisjointLabels i1l i2l i1l i2l
  , ExclusiveRows i1 i2 i
  , DispatchableVariants i1 i2 i1l i2l
  ) <= OwnedVariantInputs i1 i2 i i1l i2l

instance
  ( RowToList i1 i1l
  , RowToList i2 i2l
  , NoDuplicateLabels i1l i1l
  , NoDuplicateLabels i2l i2l
  , DisjointLabels i1l i2l i1l i2l
  , ExclusiveRows i1 i2 i
  , DispatchableVariants i1 i2 i1l i2l
  ) => OwnedVariantInputs i1 i2 i i1l i2l

-- | A merge's **record-output side**: every field has exactly one producer
-- | (disjoint rows), and combining contributions is label-driven —
-- | `MergeableRecords` supplies the runtime field names `exactRow` trims
-- | with before the gates' union.
class OwnedRecordOutputs :: Row Type -> Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  , ExclusiveRows o1 o2 o
  , MergeableRecords o1 o2 o1l o2l
  ) <= OwnedRecordOutputs o1 o2 o o1l o2l | o1 -> o1l, o2 -> o2l

instance
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  , ExclusiveRows o1 o2 o
  , MergeableRecords o1 o2 o1l o2l
  ) => OwnedRecordOutputs o1 o2 o o1l o2l

-- | A merge's **owned variant-output side** (the `×→+` merge, an emitter
-- | block, and `summed`): every case has exactly one emitter (disjoint
-- | rows), and the merged row is
-- | exactly the cases its operands emit — so a block of emitters lists
-- | the events that can occur, a case written twice is the detector's
-- | error, and a handler for a case nothing emits does not unify. No
-- | runtime evidence: a variant carries its one tag, so an operand's
-- | emission enters the merged row as it is.
class OwnedVariantOutputs :: Row Type -> Row Type -> Row Type -> RowList Type -> RowList Type -> Constraint
class
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  ) <= OwnedVariantOutputs o1 o2 o o1l o2l | o1 o2 -> o o1l o2l

-- The merged row is the operands' union with its duplicates removed, so
-- that a case two operands emit reaches the detector above and is named,
-- where a bare `Union` against a row the handlers have already fixed
-- would fail first, as an anonymous mismatch at the handlers.
instance
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , NoDuplicateLabels o1l o1l
  , NoDuplicateLabels o2l o2l
  , DisjointLabels o1l o2l o1l o2l
  , Row.Union o1 o2 u
  , Row.Nub u o
  ) => OwnedVariantOutputs o1 o2 o o1l o2l

-- =====================================================================
-- The four merges, and the one block that asks for more
-- =====================================================================


-- | The `×→×` merge: the pairing, input shared, fields owned.
class (Profunctor p, Category p) <= RecordToRecord p where
  recordToRecord
    :: forall i1 i2 i o1 o2 o o1l o2l
     . SharedRecordInputs i1 i2 i
    => OwnedRecordOutputs o1 o2 o o1l o2l
    => p { | i1 } { | o1 }
    -> p { | i2 } { | o2 }
    -> p { | i } { | o }

-- | The `×→+` merge: input shared, cases owned. Every operand is fed
-- | the whole row and emits its own cases, so the merged row is exactly
-- | the events that can occur. With no `Category` above it the class
-- | carries its **unit**, fed anything and emitting nothing, at the
-- | empty variant: an event of no case never occurs, and no function
-- | maps `{}` into `[]`, so no wire is it.
class Profunctor p <= RecordToVariant p where
  recordToVariant
    :: forall i1 i2 i o1 o2 o o1l o2l
     . SharedRecordInputs i1 i2 i
    => OwnedVariantOutputs o1 o2 o o1l o2l
    => p { | i1 } [ | o1 ]
    -> p { | i2 } [ | o2 ]
    -> p { | i } [ | o ]
  recordToVariantUnit :: forall r. p { | r } []

-- | The `+→+` merge: the copairing, cases owned, output shared.
class (Profunctor p, Category p) <= VariantToVariant p where
  variantToVariant
    :: forall i1 i2 i o1 o2 o i1l i2l
     . OwnedVariantInputs i1 i2 i i1l i2l
    => SharedVariantOutputs o1 o2 o
    => p [ | i1 ] [ | o1 ]
    -> p [ | i2 ] [ | o2 ]
    -> p [ | i ] [ | o ]

-- | The `+→×` merge: the copairing into a record, cases owned, output
-- | shared. One operand is fed at a time, and the row it releases is the
-- | merge's whole row, so nothing is remembered and nothing is withheld.
-- | With no `Category` above it the class carries its **unit**, owning
-- | no case: never fed, releasing nothing, at any row. Where `p` is a
-- | `Category` it is the wire entered from the empty variant, `lcmap
-- | case_ identity`.
class Profunctor p <= VariantToRecord p where
  variantToRecord
    :: forall i1 i2 i o1 o2 o i1l i2l
     . OwnedVariantInputs i1 i2 i i1l i2l
    => SharedRecordOutputs o1 o2 o
    => p [ | i1 ] { | o1 }
    -> p [ | i2 ] { | o2 }
    -> p [ | i ] { | o }
  variantToRecordUnit :: forall o. p [] { | o }

-- | The `+→+` merge with **both sides owned**: each operand owns the
-- | cases it is fed and the cases it answers with, and the block's rows
-- | are the unions — the coproduct's own tensor `f + g`, where the merge
-- | is its copairing `[f, g]` into one shared row. Stricter than the
-- | merge by one check: a case nothing answers with is not in the row,
-- | so a conclusion waiting for it does not unify.
summed
  :: forall p i1 i2 i o1 o2 o i1l i2l o1l o2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => OwnedVariantOutputs o1 o2 o o1l o2l
  => p [ | i1 ] [ | o1 ]
  -> p [ | i2 ] [ | o2 ]
  -> p [ | i ] [ | o ]
summed a b = variantToVariant (rmap widened a) (rmap widened b)
  where
  widened :: forall v1. [ | v1 ] -> [ | o ]
  widened = unsafeCoerce

-- =====================================================================
-- Units and residual operands: the wire at zero labels and at one
-- =====================================================================

-- | The `×→×` **unit**: the wire into `{}` at any row, owning no field.
-- | `recordToRecord f recordToRecordUnit ≈ f`, a gate counting a
-- | contribution of zero fields as none.
recordToRecordUnit :: forall p r. Category p => Profunctor p => p { | r } {}
recordToRecordUnit = lcmap (const {}) identity

-- | The `×→×` **residual operand**: the wire at the one-field row
-- | `{ rest :: c }`, the echo. Beside it a component is its own `first`:
-- | whatever `f` leaves alone rides past as `rest`'s payload
-- | (`focusField`).
recordToRecordResidual :: forall p c. Category p => p { rest :: c } { rest :: c }
recordToRecordResidual = identity

-- | The `+→+` **unit**: the wire entered from the empty variant, never
-- | fed, at any output row. `variantToVariant f variantToVariantUnit ≈ f`.
variantToVariantUnit :: forall p r. Category p => Profunctor p => p [] [ | r ]
variantToVariantUnit = lcmap case_ identity

-- | The `+→+` **residual operand**: the wire at the one-case row
-- | `[ rest :: c ]`, the echo. Beside it a component is its own `left`:
-- | the cases `f` leaves alone ride past as `rest`'s payload
-- | (`focusCase`).
variantToVariantResidual :: forall p c. Category p => p [ rest :: c ] [ rest :: c ]
variantToVariantResidual = identity

-- | The `+→×` **residual operand**: the wire from the one-case row
-- | holding the whole record, `[ rest :: { | o } ] → { | o }`, the case
-- | released as it is. Beside it a component answers its own cases and
-- | lets a row it is told pass: what a conclusion is (`capture @l` is
-- | this wire at case `l`).
variantToRecordResidual :: forall p o. Category p => Profunctor p => p [ rest :: { | o } ] { | o }
variantToRecordResidual = lcmap (on (Proxy @"rest") identity case_) identity

-- | The `×→+` **residual operand**: the wire across the one-label row,
-- | `{ rest :: c } → [ rest :: c ]`, the echo, each feed emitted as the
-- | case. Beside it a component is its own `resolve`.
recordToVariantResidual :: forall p c. Category p => Profunctor p => p { rest :: c } [ rest :: c ]
recordToVariantResidual = dimap _.rest (inj (Proxy @"rest")) identity

-- =====================================================================
-- One-sided words
-- =====================================================================

-- | Adopt a bare-input component as the reader of input field `l`, the
-- | rest of the row open: the field is read from whatever record holds it
-- | (`Cons l a b r`), as `toCase` injects into whatever variant does.
atField :: forall @l p a b c r. IsSymbol l => Row.Cons l a b r => Profunctor p => p a c -> p { | r } c
atField = lcmap (Record.get (Proxy @l))

-- | Emit a component's bare output as field `l`.
toField
  :: forall @l p a c r
   . IsSymbol l
  => Row.Cons l a () r
  => Profunctor p
  => p c a
  -> p c { | r }
toField = rmap (\a -> Record.insert (Proxy @l) a {})

-- | Adopt a bare-input component as the owner of input case `l`.
atCase :: forall @l p a b v. IsSymbol l => Row.Cons l a () v => Profunctor p => p a b -> p [ | v ] b
atCase = lcmap (on (Proxy @l) identity case_)

-- | Emit a component's bare output as case `l`, the rest of the row open:
-- | the case sits in whatever row the block shares (`Cons l a b v`, as
-- | every emitter's).
toCase
  :: forall @l p a b c v
   . IsSymbol l
  => Row.Cons l a b v
  => Profunctor p
  => p c a
  -> p c [ | v ]
toCase = rmap (inj (Proxy @l))

-- =====================================================================
-- Two-sided words: the strength at one label, the retention, the unit
-- =====================================================================

-- | The strength at one label: a component over field `l`'s value lifted
-- | to the whole row, every other field carried past it — the merge of
-- | the component, reading `l` and owning a field of its own, with the
-- | wire owning the fed row, the two re-joined by setting `l`. Its
-- | release is the merge's: a feed is answered when the component answers
-- | it, and an emission between feeds leaves with the row last fed. Law:
-- | at the closed singleton `focusField @l ≈ toField @l <<< atField @l`.
focusField
  :: forall @l p a a' b r r'
   . RecordToRecord p
  => IsSymbol l
  => Row.Cons l a b r
  => Row.Cons l a' b r'
  => p a a'
  -> p { | r } { | r' }
focusField w = rmap (\o -> Record.set (Proxy @l) o.focus o.rest) $ recordToRecord
  (dimap (Record.get (Proxy @l)) { focus: _ } w)
  (lcmap { rest: _ } recordToRecordResidual)

-- | The strength at one case: a handler of case `l`'s payload lifted to
-- | the whole row, every other case passed by — the merge of the
-- | handler, owning `l` and answering as `l`, with the wire owning every
-- | other case, coerced into the output row (`Cons l a' b v'` places `b`
-- | there; `expand` would need the `Union` the two `Cons` imply). Law: at
-- | the closed singleton `focusCase @l ≈ toCase @l <<< atCase @l`.
focusCase
  :: forall @l p a a' b v v'
   . VariantToVariant p
  => IsSymbol l
  => Row.Cons l a b v
  => Row.Cons l a' b v'
  => p a a'
  -> p [ | v ] [ | v' ]
focusCase w = lcmap (on (Proxy @l) (inj (Proxy @"focus")) (inj (Proxy @"rest") <<< unsafeCoerce)) $ variantToVariant
  (dimap (match { focus: identity }) (inj (Proxy @l)) w)
  (rmap (match { rest: identity }) variantToVariantResidual)

-- | **The cases a source is joined at**, one label or several: a source
-- | of two outcomes names both, `joined @(l1 + l2)`, since only
-- | every label at once says the source has these cases and no others —
-- | two `joined`s would leave the source's rest open to the block's other
-- | cases. A variant is a sum and `+` lists its summands, in any order and
-- | to any length.
data Or :: forall k. Symbol -> k -> Type
data Or l ls

infixr 5 type Or as +

-- | `JoinedCases ls r v v1`: `v` is exactly the cases `ls` names, and `v1`
-- | holds each of them joined with the row `r`. Decided by the labels
-- | alone.
class JoinedCases :: forall k. k -> Row Type -> Row Type -> Row Type -> Constraint
class JoinedCases ls r v v1

instance
  ( JoinedCases ls r v0 v10
  , Row.Cons l e v0 v
  , Row.Cons l { event :: e, model :: { | r } } v10 v1
  ) =>
  JoinedCases (Or l ls) r v v1
else instance
  ( Row.Cons l e () v
  , Row.Cons l { event :: e, model :: { | r } } () v1
  ) =>
  JoinedCases l r v v1


-- | **Case `l` joined with the row its emitter was fed** (`×→+`): the
-- | lens whose getter is `identity` — the record merge with the wire,
-- | the fed row riding beside the source as a field — and whose setter
-- | distributes that row into the occurrence's case, so it leaves beside
-- | the payload as one record, `{ event,
-- | model }`, under the same case. It is how an event carries the row
-- | of the **element it happened in**: an emitter inside a list element,
-- | joined there, leaves with that element's row. On `PUI` the
-- | collection words do this themselves, nesting the element's event
-- | under a label of the row fed (`gatheredOf @k @p`), so no application
-- | writes `joined`: an event already carries the row it was shown. The label
-- | **closes the source** to case `l`, and the joined case leaves closed
-- | to it too, so the source stands in an emitter block as the one
-- | emitter of `l`; a source of several
-- | outcomes names them all, `joined @(l1 + l2)`. A click is the
-- | degenerate case where the occurrence carries nothing of its own:
-- | `PUI.replayed` is this with the `{}` event dropped and the case
-- | renamed — a derivation, so no word of its own (*retention*, above).
joined
  :: forall @ls p r v v1
   . JoinedCases ls r v v1
  => RecordToRecord p
  => p { | r } [ | v ]
  -> p { | r } [ | v1 ]
joined = joinedEvery

joinedEvery :: forall p r v v1. RecordToRecord p => p { | r } [ | v ] -> p { | r } [ | v1 ]
joinedEvery source = rmap (\o -> withModel o.model o.event) $ recordToRecord
  (toField @"event" source)
  (toField @"model" identity)
  where
  withModel :: { | r } -> [ | v ] -> [ | v1 ]
  withModel r e = case (unsafeCoerce e :: VariantRep _) of
    VariantRep rep -> unsafeCoerce (VariantRep { type: rep.type, value: { event: rep.value, model: r } })

-- | Case `l`, **unshown**: the faceless `+→×` leaf owning case `l` and
-- | showing nothing of it — `blank` with a name — wherever the case came
-- | from, an emitter or a `+→+` block. It is the status `PUI`'s `capture @l`
-- | opens with (`capture @l = unshown @l # concluding @l`), and it declares an
-- | outcome case of an action that is only merged, never concluded, where
-- | the merge needs the case named and there is no face to name it
-- | (`unshown @l # action f`). `lcmap (const {}) identity`, like `blank`.
unshown :: forall @l p a v. Row.Cons l a () v => Category p => Profunctor p => p [ | v ] {}
unshown = lcmap (const {}) identity
