-- | The algebra of **row profunctors**: profunctors whose two sides are
-- | records or variants over rows, combined by one merge per shape.
-- |
-- | ## Shapes
-- |
-- | A `Record` (`{|a}`) holds **every field at once**. A `Variant`
-- | (`[|a]`) holds **one case at a time**. A field's or a case's name is
-- | its **label**. A **component** is a `p a b`, fed `a` and emitting
-- | `b`. Each combination of the
-- | two on a profunctor's two sides is a shape, named by its class — and
-- | a module beside it holds its reading and its qualified-`do` block.
-- |
-- | ```
-- | shape             type         unit                  residual operand
-- | ----------------  -----------  --------------------  ------------------------
-- | RecordToRecord    p {|a} {|b}  recordToRecordUnit    recordToRecordResidual
-- | VariantToVariant  p [|a] [|b]  variantToVariantUnit  variantToVariantResidual
-- | RecordToVariant   p {|a} [|b]  recordToVariantUnit   recordToVariantResidual
-- | VariantToRecord   p [|a] {|b}  variantToRecordUnit   variantToRecordResidual
-- | ```
-- |
-- | A shape is written with the two brackets between a component's rows,
-- | its input's closing bracket and its output's opening one: `}[` is
-- | `RecordToVariant`, as in `p { | a } [ | b ]`. A shape's **strength**
-- | lifts a component beside a carried `c`, as `Strong`'s
-- | `first :: p a b -> p (Tuple a c) (Tuple b c)` does. Only the diagonals'
-- | have a class in the ecosystem (`Strong`, `Choice`), and no shape has
-- | one here: a strength is written over its merge (*The residual
-- | operand*). `}{` and `][` are the **diagonals**; `}[` and `]{` are
-- | **mixed**.
-- |
-- | ## The merge
-- |
-- | Each shape's class is one **merge** of two **operands**, with one side
-- | **shared** (one row common to every operand) and one **owned** (split
-- | into disjoint parts, one per operand), decided by the input. A record
-- | is copied, so a record input is shared: every operand is fed and every
-- | operand answers, each giving a part of the output, and the output is
-- | owned. A case has one operand answering it, so a variant input is
-- | owned: one operand is fed and one answers, so what it gives is the
-- | whole output, and the output is shared.
-- |
-- | ```
-- | shape  merge             in           out
-- | -----  ----------------  -----------  ------------
-- | }{     recordToRecord    shared       fields owned
-- | }[     recordToVariant   shared       cases owned
-- | ][     variantToVariant  cases owned  shared
-- | ]{     variantToRecord   cases owned  shared
-- | ```
-- |
-- | ## The tensor law
-- |
-- | A merge fed a record has its shape's tensor type — the strength's
-- | type with a second component where the carried `c` stood — up to
-- | copying the record; a merge fed a variant is the copairing.
-- |
-- | ```
-- | shape  strength: p a b ->  merge of p a b and p c d
-- | -----  -----------------  ----------------------------
-- | }{     p (a × c) (b × c)  p (a × c) (b × d)
-- | }[     p (a × c) (b + c)  p (a × c) (b + d)
-- | ][     p (a + c) (b + c)  p (a + c) b, where b = d
-- | ]{     p (a + c) (b × c)  p (a + c) b, where b = d
-- | ```
-- |
-- | The free map `a → a × a` is why a record input may be shared; the
-- | free map `b + b → b`, at a variant or a record `b` alike, is why the
-- | output of a merge fed a variant is. At `}[` **time** decides which
-- | operand answers. At `]{` nothing is remembered: the operand fed
-- | emits the whole row, so the merge is not the tensor `b × d`, and
-- | the memory that would supply the fields not fed is no merge's.
-- |
-- | ## The unit
-- |
-- | Every merge has a unit that owns nothing, giving a commutative
-- | monoid: `merge f unit ≈ f`. Its type is polymorphic where shared,
-- | empty where owned. On the diagonals it is `identity` at the empty
-- | row; the mixed classes carry it as a method, since no function maps
-- | `{}` into `[]`.
-- |
-- | ## The residual operand
-- |
-- | Every merge has a residual operand, `identity` at the one label `rest`;
-- | beside it a component is its shape's strength, at every shape but
-- | `]{`. At one label a record and a variant are both their payload,
-- | `[ rest :: c ] ≅ c ≅ { rest :: c }`, so `identity` is a residual
-- | operand at every shape. `merge f residual` is `Strong`'s `first f`
-- | at `}{`, `Choice`'s `left f` at `][`, and at `}[` the strength of
-- | the table above: every `c` fed leaves as the case `rest`, every
-- | emission of `f` as its own. At `]{` the residual is `identity` from
-- | the one-case row holding the whole record, and beside it a
-- | component answers its own cases and lets a row it is fed pass.
-- | That is not the `]{` strength, whose pair of an emission and the
-- | carried `c` last fed needs memory the merge does not have: what is
-- | remembered between cases is a field of a row, never a merge's.
-- |
-- | ## The single-label grid
-- |
-- | At one label a record and a variant are both their payload. The grid
-- | uses that three ways: on both sides with the rest threaded, on the
-- | input side, on the output side.
-- |
-- | ```
-- |           both sides, rest threaded  input side  output side
-- | --------  -------------------------  ----------  -----------
-- | records   focusField                 atField     toField
-- | variants  focusCase                  atCase      toCase
-- | ```
-- |
-- | A focus is the diagonal merge beside the residual operand. At the
-- | closed singleton it is its two halves: `focusField @l ≈ toField @l
-- | <<< atField @l`, and likewise over cases.
-- |
-- | ## The other words
-- |
-- | `joined @l` is the record strength at `}[`: each emitted case `l`
-- | leaves as `{ payload, fed }`, its payload beside the row fed.
-- | `distributed @l` is the same strength with the payload written into the
-- | row: every emitted case leaves as the row fed with its payload under
-- | field `l`. `dropped @l` is the `]{` operand owning case `l` and
-- | emitting `{}`.
-- |
-- | ## What is deliberately not here
-- |
-- | A component is typed at one row, so no word narrows its input or
-- | widens its output, and there is no coercion: a sub-row the
-- | component should see is nested in its row. There is no strength
-- | class and no co-strength: a strength is its merge beside the
-- | residual operand, and what a loop would hide is a field of the row
-- | (on `PUI`, the one loop is `looped`, over the whole row).
-- |
-- | ## Definiteness
-- |
-- | A record is more definite with more fields, a variant with fewer
-- | cases. Every diagonal word is in one of three cells: it **passes**
-- | the row (emits the row it is fed), **refines** it (emits it more
-- | definite: more fields, fewer cases) or **replaces** it (emits a new
-- | row stated in terms of the old). Along a diagonal, composition
-- | refines a row and a merge re-presents it: a merge beside the residual
-- | operand refines; a bare merge replaces.
-- |
-- | ## The laws
-- |
-- | Read off the shapes alone, a record holding every field at once and a
-- | variant one case at a time: two constrain components, four constrain
-- | merges. A **script** interleaves feeds (a row at a record input, a
-- | case at a variant input) and operands' own emissions; a **step** is
-- | one feed or one emission and everything it causes synchronously. `≈`
-- | is equal emissions of the component under every script, up to
-- | stutter at a record output; `⊑` is "emits a subsequence of".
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
-- |                 }{                }[              ][          ]{
-- | --------------  ----------------  --------------  ----------  ----------
-- | 1 repetition    owed              nothing owed    —           —
-- | 2 answer        a row, once       nothing owed    —           —
-- | 3 symmetry,     the same at every shape
-- |   associativity
-- | 4 projection    whole row         whole row       own cases   own cases
-- | 5 preservation  of 1 and 2        vacuous         vacuous     vacuous
-- | 6 monotonicity  the same at every shape
-- | ```
-- |
-- | What a `}[` component emits on a feed is its own protocol (on `PUI`,
-- | arming), not a law. Each shape module reads the laws in full.
-- |
-- | ## The constraint vocabulary
-- |
-- | A merge's signature is one row variable on its shared side and one
-- | class on its owned side; the rest of the constraint vocabulary is
-- | evidence for that class. A shared side is the same row on both
-- | operands and on the merge, so it is written as one variable and needs
-- | no class: `recordToRecord :: p { | i } { | o1 } -> p { | i } { | o2 }
-- | -> p { | i } { | o }`. An owned side is three rows — each operand's
-- | part and their whole — related by `OwnedFieldsOut`, `OwnedCasesOut`
-- | or `OwnedCasesIn`: the parts have no label in common
-- | (`DisjointLabels`, which names the label), and the whole is their
-- | union. A side whose parts an instance tells apart at run time has
-- | one member, each part's labels as strings (`casesOwnedIn`,
-- | `fieldsOwnedOut`): a variant input is routed by comparing a case's
-- | tag with them, and a record output is put together from each
-- | operand's own fields, read by them. An emitted case is forwarded as
-- | it is, so `OwnedCasesOut` has no member.
module Data.Profunctor.Row
  ( class OwnedCasesIn
  , casesOwnedIn
  , class OwnedFieldsOut
  , fieldsOwnedOut
  , class OwnedCasesOut
  , class DisjointLabels
  , class LabelsDoc
  , class LabelAbsent
  , class LabelAbsentK
  , class RecordToRecord
  , recordToRecord
  , recordToRecordUnit
  , recordToRecordResidual
  , class RecordToVariant
  , recordToVariant
  , recordToVariantUnit
  , recordToVariantResidual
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
  , distributed
  , dropped
  , class Distributed
  , Ocular
  )
  where

import Prelude (class Category, const, identity, ($), (<<<))

import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (case_, inj, match, on)
import Data.Array (fromFoldable)
import Data.Variant.Internal (class RowLabels, VariantRep(..), rowLabels)
import Prim.Ordering (Ordering, LT, EQ, GT)
import Prim.Row (class Cons, class Nub, class Union) as Row
import Prim.RowList (class RowToList, RowList)
import Prim.RowList (Cons, Nil) as RL
import Prim.Symbol (class Append, class Compare) as Symbol
import Prim.TypeError (class Fail, Above, Beside, Text)
import Record (get, insert, set) as Record
import Record.Unsafe (unsafeSet)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

-- =====================================================================
-- Custom diagnostics
-- =====================================================================
--
-- A label duplicated on an owned merge side is named: this detector
-- walks both label lists and, on the first shared label, fails with a
-- message that *names* it — and, so the offending operand can be found
-- at a glance, writes **both operands' full label sets** into the error
-- via `LabelsDoc`.

-- | Write a `RowList`'s labels as one type-level `Symbol` — `"a, b, c"` —
-- | for use inside `Fail` messages (the `Text`-level sibling of
-- | `RowLabels`).
class LabelsDoc :: forall k. RowList k -> Symbol -> Constraint
class LabelsDoc rl s | rl -> s

instance LabelsDoc RL.Nil ""
else instance LabelsDoc (RL.Cons l a RL.Nil) l
else instance (LabelsDoc rest s, Symbol.Append ", " s s', Symbol.Append l s' out) => LabelsDoc (RL.Cons l a rest) out

-- The walker threads the *original* two lists alongside (callers pass the
-- lists twice: `DisjointLabels l1 l2 l1 l2`), so the failure instance can
-- write both operands' complete label sets.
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
              (Text "On an owned merge side each label belongs to exactly one operand: every record-output field has ONE producer, every variant-input case has ONE operand answering it, every emitted case has ONE operand emitting it.")
              (Text "Look for the label written twice in this `do` block.")))
      )
  ) => LabelAbsentK EQ l rest own other
instance LabelAbsent l rest own other => LabelAbsentK LT l rest own other
instance LabelAbsent l rest own other => LabelAbsentK GT l rest own other

-- =====================================================================
-- The owned merge sides: one class per side
-- =====================================================================
--
-- Each relates three rows, the operands' parts and their whole: the
-- parts disjoint, the whole their union. The two an instance acts on by
-- label have one member, each part's labels, and what produces it is
-- their instance's context and nothing else. A word typed at rows it
-- cannot inspect (`supplied`, `acknowledged`, a `do` block's `bind`) holds
-- the class and hands its merge exactly those rows, so the solver
-- answers with the word's own constraint and never opens the instance;
-- a word whose operand's row inference leaves open states it
-- (`introduced`).

-- | **Cases owned in**, a merge's variant input: every case has exactly
-- | one operand answering it. A case of the whole is routed to the operand owning it by
-- | its tag, compared with that operand's labels (`casesOwnedIn`).
class OwnedCasesIn :: Row Type -> Row Type -> Row Type -> Constraint
class OwnedCasesIn i1 i2 i where
  casesOwnedIn :: Proxy i1 -> Proxy i2 -> Proxy i -> { first :: Array String, second :: Array String }

instance
  ( RowToList i1 i1l
  , RowToList i2 i2l
  , DisjointLabels i1l i2l i1l i2l
  , Row.Union i1 i2 i
  , RowLabels i1l
  , RowLabels i2l
  ) => OwnedCasesIn i1 i2 i where
  casesOwnedIn _ _ _ = { first: fromFoldable (rowLabels (Proxy @i1l)), second: fromFoldable (rowLabels (Proxy @i2l)) }

-- | **Fields owned out**, a merge's record output: every field has
-- | exactly one producer. The whole is put together from each operand's
-- | own fields, read by label (`fieldsOwnedOut`, each part's labels). A
-- | record's type never guarantees that its runtime object carries only
-- | the declared labels: a shared input is fed whole to every operand, so
-- | one that passes its input on emits every field of the whole while typed
-- | at its own part. Reading by label keeps a stale copy of a sibling's
-- | field from shadowing the sibling's own.
class OwnedFieldsOut :: Row Type -> Row Type -> Row Type -> Constraint
class OwnedFieldsOut o1 o2 o where
  fieldsOwnedOut :: Proxy o1 -> Proxy o2 -> Proxy o -> { first :: Array String, second :: Array String }

instance
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , DisjointLabels o1l o2l o1l o2l
  , Row.Union o1 o2 o
  , RowLabels o1l
  , RowLabels o2l
  ) => OwnedFieldsOut o1 o2 o where
  fieldsOwnedOut _ _ _ = { first: fromFoldable (rowLabels (Proxy @o1l)), second: fromFoldable (rowLabels (Proxy @o2l)) }

-- | **Cases owned out**, a merge's variant output (the `}[` merge): every
-- | case has exactly one operand emitting it, and the whole is exactly
-- | the cases its operands emit — so the merge lists the cases
-- | that can be emitted, a case written twice is the detector's error, and a
-- | consumer of a case nothing emits does not unify. No
-- | runtime evidence: a variant carries its one tag, so an operand's
-- | emission enters the whole as it is.
class OwnedCasesOut :: Row Type -> Row Type -> Row Type -> Constraint
class OwnedCasesOut o1 o2 o

-- The whole is the operands' union with its duplicates removed, so that
-- a case two operands emit reaches the detector and is named, where a
-- bare `Union` against a row the `][` components consuming the merge
-- have already fixed would fail first, as an anonymous mismatch at
-- those components.
instance
  ( RowToList o1 o1l
  , RowToList o2 o2l
  , DisjointLabels o1l o2l o1l o2l
  , Row.Union o1 o2 u
  , Row.Nub u o
  ) => OwnedCasesOut o1 o2 o

-- =====================================================================
-- The four merges
-- =====================================================================


-- | The `}{` merge: the pairing, input shared, fields owned.
class (Profunctor p, Category p) <= RecordToRecord p where
  recordToRecord
    :: forall i o1 o2 o
     . OwnedFieldsOut o1 o2 o
    => p { | i } { | o1 }
    -> p { | i } { | o2 }
    -> p { | i } { | o }

-- | The `}[` merge: input shared, cases owned. Every operand is fed
-- | the whole row and emits its own cases, so the merged row is exactly
-- | the cases that can be emitted. With no `Category` above it the
-- | class carries its **unit**, fed anything and emitting nothing, at the
-- | empty variant: it has no case to emit, and no function
-- | maps `{}` into `[]`, so it is no `identity`.
class Profunctor p <= RecordToVariant p where
  recordToVariant
    :: forall i o1 o2 o
     . OwnedCasesOut o1 o2 o
    => p { | i } [ | o1 ]
    -> p { | i } [ | o2 ]
    -> p { | i } [ | o ]
  recordToVariantUnit :: forall r. p { | r } []

-- | The `][` merge: the copairing, cases owned, output shared.
class (Profunctor p, Category p) <= VariantToVariant p where
  variantToVariant
    :: forall i1 i2 i o
     . OwnedCasesIn i1 i2 i
    => p [ | i1 ] [ | o ]
    -> p [ | i2 ] [ | o ]
    -> p [ | i ] [ | o ]

-- | The `]{` merge: the copairing into a record, cases owned, output
-- | shared. One operand is fed at a time, and the row it emits is the
-- | merge's whole row, so nothing is remembered and nothing is withheld.
-- | With no `Category` above it the class carries its **unit**, owning
-- | no case: never fed, emitting nothing, at any row. Where `p` is a
-- | `Category` it is `identity` entered from the empty variant, `lcmap
-- | case_ identity`.
class Profunctor p <= VariantToRecord p where
  variantToRecord
    :: forall i1 i2 i o
     . OwnedCasesIn i1 i2 i
    => p [ | i1 ] { | o }
    -> p [ | i2 ] { | o }
    -> p [ | i ] { | o }
  variantToRecordUnit :: forall o. p [] { | o }

-- =====================================================================
-- Units and residual operands: `identity` at zero labels and at one
-- =====================================================================

-- | The `}{` **unit**: `identity` into `{}` at any row, owning no field.
-- | `recordToRecord f recordToRecordUnit ≈ f` (on `PUI`, the record gate
-- | counts a contribution of zero fields as none).
recordToRecordUnit :: forall p r. Category p => Profunctor p => p { | r } {}
recordToRecordUnit = lcmap (const {}) identity

-- | The `}{` **residual operand**: `identity` at the one-field row
-- | `{ rest :: c }`. Beside it a component is its own `first`:
-- | whatever `f` leaves alone rides past as `rest`'s payload
-- | (`focusField`).
recordToRecordResidual :: forall p c. Category p => p { rest :: c } { rest :: c }
recordToRecordResidual = identity

-- | The `][` **unit**: `identity` entered from the empty variant, never
-- | fed, at any output row. `variantToVariant f variantToVariantUnit ≈ f`.
variantToVariantUnit :: forall p r. Category p => Profunctor p => p [] [ | r ]
variantToVariantUnit = lcmap case_ identity

-- | The `][` **residual operand**: `identity` at the one-case row
-- | `[ rest :: c ]`. Beside it a component is its own `left`:
-- | the cases `f` leaves alone ride past as `rest`'s payload
-- | (`focusCase`).
variantToVariantResidual :: forall p c. Category p => p [ rest :: c ] [ rest :: c ]
variantToVariantResidual = identity

-- | The `]{` **residual operand**: `identity` from the one-case row
-- | holding the whole record, `[ rest :: { | o } ] → { | o }`, the case
-- | emitted as it is. Beside it a component answers its own cases and
-- | lets the row of every other case pass.
variantToRecordResidual :: forall p o. Category p => Profunctor p => p [ rest :: { | o } ] { | o }
variantToRecordResidual = lcmap (on (Proxy @"rest") identity case_) identity

-- | The `}[` **residual operand**: `identity` across the one-label row,
-- | `{ rest :: c } → [ rest :: c ]`, each feed emitted as the case.
-- | Beside it a component is its own `resolve`.
recordToVariantResidual :: forall p c. Category p => Profunctor p => p { rest :: c } [ rest :: c ]
recordToVariantResidual = dimap _.rest (inj (Proxy @"rest")) identity

-- =====================================================================
-- One-sided words
-- =====================================================================

-- | A bare-input component fed field `l` of the row, the rest of the
-- | row open: the field is read from whatever record holds it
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

-- | A bare-input component answering case `l` of the row.
atCase :: forall @l p a b v. IsSymbol l => Row.Cons l a () v => Profunctor p => p a b -> p [ | v ] b
atCase = lcmap (on (Proxy @l) identity case_)

-- | Emit a component's bare output as case `l`, the rest of the row open:
-- | the case sits in whatever row the merge shares (`Cons l a b v`).
toCase
  :: forall @l p a b c v
   . IsSymbol l
  => Row.Cons l a b v
  => Profunctor p
  => p c a
  -> p c [ | v ]
toCase = rmap (inj (Proxy @l))

-- =====================================================================
-- Two-sided words: the strengths at one label, `joined`, `distributed`, `dropped`
-- =====================================================================

-- | The strength at one label: a component over field `l`'s value lifted
-- | to the whole row, every other field carried past it — the merge of
-- | the component, reading `l` and owning a field of its own, with
-- | `identity` owning the fed row, the two re-joined by setting `l`. Its
-- | emission is the merge's: a feed is answered when the component answers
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

-- | The strength at one case: a component over case `l`'s payload lifted
-- | to the whole row, every other case passed by — the merge of the
-- | component, owning `l` and answering as `l`, with `identity` owning every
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

-- | **Case `l` joined with the row fed** (`}[`): the record merge of the
-- | component `joined` wraps with `identity`, the fed row riding beside
-- | the component as a field, that row then put into the emitted case,
-- | so it leaves beside the payload as one record, `{ payload, fed }`,
-- | under the same case. The label **closes the component** to case
-- | `l`, and the joined case leaves closed to it too, so the component
-- | stands in a `}[` merge as the one operand emitting `l`. A component
-- | of several cases has `distributed`, which reads them off its row. The
-- | degenerate one is a case that carries nothing of its own, `{}`:
-- | dropping it and renaming the case is a derivation, so it has no
-- | word here.
joined
  :: forall @l p r e v v1
   . Row.Cons l e () v
  => Row.Cons l { payload :: e, fed :: { | r } } () v1
  => RecordToRecord p
  => p { | r } [ | v ]
  -> p { | r } [ | v1 ]
joined source = rmap (\o -> withFed o.fed o.emitted) $ recordToRecord
  (toField @"emitted" source)
  (toField @"fed" identity)
  where
  withFed :: { | r } -> [ | v ] -> [ | v1 ]
  withFed r e = case (unsafeCoerce e :: VariantRep _) of
    VariantRep rep -> unsafeCoerce (VariantRep { type: rep.type, value: { payload: rep.value, fed: r } })

-- | `Distributed l r vl w`: the record `r` distributed over the cases of
-- | the row list `vl`, `r × Σ aᵢ → Σ (r × aᵢ)`: `w` holds each case, its
-- | payload `a` become the row `r` with `a` under field `l`. Decided by
-- | the cases alone.
class Distributed :: Symbol -> Row Type -> RowList Type -> Row Type -> Constraint
class Distributed l r vl w | l r vl -> w

instance Distributed l r RL.Nil ()

instance
  ( Distributed l r tl w0
  , Row.Cons l a r lr
  , Row.Cons c { | lr } w0 w
  ) =>
  Distributed l r (RL.Cons c a tl) w

-- | **Every case nested in the row fed** (`}[`): `joined`'s sibling, the
-- | payload written into the row under field `l` rather than set beside
-- | it. Each case the component emits leaves under its own label,
-- | carrying the row the component was last fed with the case's payload
-- | under `l`. Where `joined` is told the case it closes the component
-- | to, this one reads them off the component's row, so its one label is
-- | the field's. The record merge of the component with `identity`, as
-- | `joined` is; a case emitted before any feed is withheld, the merge's.
distributed
  :: forall @l p r v vl w
   . IsSymbol l
  => RowToList v vl
  => Distributed l r vl w
  => RecordToRecord p
  => p { | r } [ | v ]
  -> p { | r } [ | w ]
distributed source = rmap (\o -> distribute o.fed o.emitted) $ recordToRecord
  (toField @"emitted" source)
  (toField @"fed" identity)
  where
  distribute :: { | r } -> [ | v ] -> [ | w ]
  distribute r e = case (unsafeCoerce e :: VariantRep _) of
    VariantRep rep -> unsafeCoerce (VariantRep { type: rep.type, value: unsafeSet (reflectSymbol (Proxy @l)) rep.value r })

-- | Case `l`, **dropped**: the `]{` operand owning case `l` and emitting
-- | `{}` whatever the case carries. `lcmap (const {}) identity`.
dropped :: forall @l p a v. Row.Cons l a () v => Category p => Profunctor p => p [ | v ] {}
dropped = lcmap (const {}) identity

-- =====================================================================
-- Oculars
-- =====================================================================

-- | The transpose of an optic: the optic families quantify the *profunctor*
-- | (`Lens s t a b = forall p. Strong p => Optic p s t a b`) to gain
-- | access to the data; fix the profunctor and quantify the *data* instead
-- | and you gain access to the profunctor — a shape-preserving wrapper,
-- | which by parametricity cannot read or produce a value flowing through
-- | it. The data is quantified over every type, so an ocular wraps a
-- | component at any shape. It is the endomorphism monoid of `p`
-- | (`identity` and `<<<`), so every ocular commutes with the `dimap`-only
-- | words for free. Sliding past the **merges** is the extra law, and
-- | the admission test for anything called an ocular, one equation at
-- | each shape's merge, for every operand `v` that is `identity` under
-- | maps:
-- |
-- | ```
-- | ocular (merge w v) = merge (ocular w) v
-- | ```
-- |
-- | On the diagonals `v = identity`, the residual operand, makes it the
-- | strength law (`ocular (focusField w) = focusField (ocular w)`,
-- | `focusCase` likewise). At `]{` `identity` under a map is such a `v`;
-- | at `}[` so is `identity` read at the shape, passing a changed field
-- | as its case. An `Ocular` owes all four equations; a wrapper typed at
-- | one shape only owes the one at its shape. A wrapper that observes
-- | what flows through — counts, buffers, replays or withholds it —
-- | breaks them, since inside the merge it sees what the merge withholds
-- | and outside what `v` emits: it is no ocular, and its signature is
-- | written out. No type tells the two apart, so the law is the test.
type Ocular :: (Type -> Type -> Type) -> Type
type Ocular p = forall a b. p a b -> p a b
