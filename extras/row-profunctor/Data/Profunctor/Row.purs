-- | The algebra of **row profunctors**: profunctors whose two sides are
-- | records or variants over rows, combined by one merge per shape.
-- |
-- |   1. A row profunctor has a record or a variant on each side, and each
-- |      of the four combinations is a shape, named by its class.
-- |   2. Each shape's class is one merge of two operands, with one side
-- |      shared and one owned, decided by its input alone.
-- |   3. A merge fed a record has its shape's tensor type, up to copying
-- |      the record; a merge fed a variant is the copairing.
-- |   4. Every merge has a unit that owns nothing, and with it the merge is
-- |      a commutative monoid.
-- |   5. Every merge has a residual operand, the wire at the one label
-- |      `rest`; beside it a component is its shape's strength, at every
-- |      shape but `]{`.
-- |   6. Every co-strength retracts its strength exactly, seeded where the
-- |      loop is dead unprimed.
-- |   7. At one label a record and a variant are both their payload, and
-- |      the single-label grid uses that three ways.
-- |   8. `joined` and `untold` each specialise one shape.
-- |   9. A stage is typed at one row, so no word narrows its input or
-- |      widens its output.
-- |  10. Along a diagonal, composition refines a row and a merge
-- |      re-presents it.
-- |  11. The six laws are read off the shapes alone: two bind components,
-- |      four bind merges.
-- |  12. A merge's signature is one row variable on its shared side and
-- |      one class on its owned side, and the rest of the constraint
-- |      vocabulary is evidence for that class.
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
-- | A shape is written with the two brackets between a component's rows,
-- | its input's closing bracket and its output's opening one: `}[` is
-- | `RecordToVariant`, as in `p { | a } [ | b ]`.
-- |
-- | `*` marks a coined strength. The first two shapes are the
-- | **diagonals**, `}{` and `][`; the last two are **mixed**, `}[` and
-- | `]{`.
-- |
-- | ## The merge
-- |
-- | **Each shape's class is one merge of two operands, with one side
-- | shared and one owned, decided by its input alone.**
-- |
-- | A record is copied, so a record input is shared: every operand is fed
-- | and every operand answers, so each gives a part of the output, and the
-- | output is owned. A case has one handler, so a variant input is owned:
-- | one operand is fed and one answers, so what it gives is the whole
-- | output, and the output is shared.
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
-- | **A merge fed a record has its shape's tensor type, the strength's
-- | type with a second component where the bystander stood, up to copying
-- | the record; a merge fed a variant is the copairing.**
-- |
-- | ```
-- | shape  strength   p a b ->           merge of p a b and p c d
-- | -----  ---------  -----------------  ----------------------------
-- | }{     Strong     p (a × c) (b × c)  p (a × c) (b × d)
-- | }[     Resolving  p (a × c) (b + c)  p (a × c) (b + d)
-- | ][     Choice     p (a + c) (b + c)  p (a + c) b, where b = d
-- | ]{     Retaining  p (a + c) (b × c)  p (a + c) b, where b = d
-- | ```
-- |
-- | The free map `a → a × a` is why a record input may be shared; the
-- | free map `b + b → b`, at a variant or a record `b` alike, is why the
-- | output of a merge fed a variant is. At `}[` **time** decides which
-- | operand answers. At `]{` nothing is remembered: the operand fed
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
-- | but `]{`.**
-- |
-- | At one label a record and a variant are both their payload,
-- | `[ rest :: c ] ≅ c ≅ { rest :: c }`, so the wire is a residual operand
-- | at every shape. `merge f residual` is `first f`, `left f` and
-- | `resolve f` in turn. At `]{` the residual is the wire from the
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
-- | **`joined` and `untold` each specialise one shape.**
-- |
-- | `joined @l` is the record strength at `}[`: each occurrence of `l`
-- | leaves as `{ event, model }`. `untold @l` is the `]{` unit owning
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
-- |                 }{                }[              ][          ]{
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
-- | Arming, a `}[` component firing only on a cause outside its input, is a
-- | component's own protocol, not a law. Each shape module reads the laws
-- | in full.
-- |
-- | ## The constraint vocabulary
-- |
-- | **A merge's signature is one row variable on its shared side and one
-- | class on its owned side, and the rest of the constraint vocabulary is
-- | evidence for that class.**
-- |
-- | A shared side is the same row on both operands and on the merge, so
-- | it is written as one variable and needs no class: `recordToRecord ::
-- | p { | i } { | o1 } -> p { | i } { | o2 } -> p { | i } { | o }`. An
-- | owned side is three rows, each operand's part and their whole, related
-- | by `OwnedFieldsOut`, `OwnedCasesOut` or
-- | `OwnedCasesIn`: the parts have no label in common
-- | (`DisjointLabels`, which names the label), and the whole is their
-- | union. A side whose parts the carrier tells apart at run time has one
-- | member, each part's labels as strings (`casesOwnedIn`,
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
  , untold
  , class JoinedCases
  , Or
  , type (+)
  )
  where

import Prelude (class Category, const, identity, ($), (<<<))

import Data.Profunctor (class Profunctor, dimap, lcmap, rmap)
import Data.Symbol (class IsSymbol)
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
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

-- =====================================================================
-- Custom diagnostics
-- =====================================================================
--
-- A label duplicated on an owned merge side is named: this detector
-- walks both label lists and, on the first shared label, fails with a
-- message that *names* it — and, so the offending operand can be found
-- at a glance, renders **both operands' full label sets** into the error
-- via `LabelsDoc`.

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

-- =====================================================================
-- The owned merge sides: one class per side
-- =====================================================================
--
-- Each relates three rows, the operands' parts and their whole: the
-- parts disjoint, the whole their union. The two the carrier acts on by
-- label have one member, each part's labels, and what produces it is
-- their instance's context and nothing else. A word typed at rows it
-- cannot inspect (`supplied`, `acknowledged`, a block's `bind`) holds
-- the class and hands its merge exactly those rows, so the solver
-- answers with the word's own constraint and never opens the instance;
-- a word whose operand's row inference leaves open states it
-- (`introduced`).

-- | **Cases owned in**, a merge's variant input: every case has exactly
-- | one handler. A case of the whole is routed to the operand owning it by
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
-- | one that echoes its input emits every field of the whole while typed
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

-- | **Cases owned out**, a merge's variant output (the `}[` merge, an
-- | emitter block): every case has exactly one emitter, and the whole is
-- | exactly the cases its operands emit — so a block of emitters lists
-- | the events that can occur, a case written twice is the detector's
-- | error, and a handler for a case nothing emits does not unify. No
-- | runtime evidence: a variant carries its one tag, so an operand's
-- | emission enters the whole as it is.
class OwnedCasesOut :: Row Type -> Row Type -> Row Type -> Constraint
class OwnedCasesOut o1 o2 o

-- The whole is the operands' union with its duplicates removed, so that
-- a case two operands emit reaches the detector and is named, where a
-- bare `Union` against a row the handlers have already fixed would fail
-- first, as an anonymous mismatch at the handlers.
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
-- | the events that can occur. With no `Category` above it the class
-- | carries its **unit**, fed anything and emitting nothing, at the
-- | empty variant: an event of no case never occurs, and no function
-- | maps `{}` into `[]`, so no wire is it.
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
-- | shared. One operand is fed at a time, and the row it releases is the
-- | merge's whole row, so nothing is remembered and nothing is withheld.
-- | With no `Category` above it the class carries its **unit**, owning
-- | no case: never fed, releasing nothing, at any row. Where `p` is a
-- | `Category` it is the wire entered from the empty variant, `lcmap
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
-- Units and residual operands: the wire at zero labels and at one
-- =====================================================================

-- | The `}{` **unit**: the wire into `{}` at any row, owning no field.
-- | `recordToRecord f recordToRecordUnit ≈ f`, a gate counting a
-- | contribution of zero fields as none.
recordToRecordUnit :: forall p r. Category p => Profunctor p => p { | r } {}
recordToRecordUnit = lcmap (const {}) identity

-- | The `}{` **residual operand**: the wire at the one-field row
-- | `{ rest :: c }`, the echo. Beside it a component is its own `first`:
-- | whatever `f` leaves alone rides past as `rest`'s payload
-- | (`focusField`).
recordToRecordResidual :: forall p c. Category p => p { rest :: c } { rest :: c }
recordToRecordResidual = identity

-- | The `][` **unit**: the wire entered from the empty variant, never
-- | fed, at any output row. `variantToVariant f variantToVariantUnit ≈ f`.
variantToVariantUnit :: forall p r. Category p => Profunctor p => p [] [ | r ]
variantToVariantUnit = lcmap case_ identity

-- | The `][` **residual operand**: the wire at the one-case row
-- | `[ rest :: c ]`, the echo. Beside it a component is its own `left`:
-- | the cases `f` leaves alone ride past as `rest`'s payload
-- | (`focusCase`).
variantToVariantResidual :: forall p c. Category p => p [ rest :: c ] [ rest :: c ]
variantToVariantResidual = identity

-- | The `]{` **residual operand**: the wire from the one-case row
-- | holding the whole record, `[ rest :: { | o } ] → { | o }`, the case
-- | released as it is. Beside it a component answers its own cases and
-- | lets a row it is told pass: what a conclusion is (`capture @l` is
-- | this wire at case `l`).
variantToRecordResidual :: forall p o. Category p => Profunctor p => p [ rest :: { | o } ] { | o }
variantToRecordResidual = lcmap (on (Proxy @"rest") identity case_) identity

-- | The `}[` **residual operand**: the wire across the one-label row,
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


-- | **Case `l` joined with the row its emitter was fed** (`}[`): the
-- | lens whose getter is `identity` — the record merge with the wire,
-- | the fed row riding beside the source as a field — and whose setter
-- | distributes that row into the occurrence's case, so it leaves beside
-- | the payload as one record, `{ event,
-- | model }`, under the same case. It is how an event carries the row
-- | of the **element it happened in**: an emitter inside a list element,
-- | joined there, leaves with that element's row. On `PUI` the
-- | collection words do this themselves, nesting the element's event
-- | under a label of the row fed (`gatheredOf @k @p`), so no application
-- | writes `joined`: an event already carries the row it was told. The label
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
joined source = rmap (\o -> withModel o.model o.event) $ recordToRecord
  (toField @"event" source)
  (toField @"model" identity)
  where
  withModel :: { | r } -> [ | v ] -> [ | v1 ]
  withModel r e = case (unsafeCoerce e :: VariantRep _) of
    VariantRep rep -> unsafeCoerce (VariantRep { type: rep.type, value: { event: rep.value, model: r } })

-- | Case `l`, **untold**: the faceless `]{` leaf owning case `l` and
-- | telling nothing of it — `blank` with a name — wherever the case came
-- | from, an emitter or a `][` block. It is the status `PUI`'s `capture @l`
-- | opens with (`capture @l = untold @l # concluding @l`). `lcmap (const
-- | {}) identity`, like `blank`.
untold :: forall @l p a v. Row.Cons l a () v => Category p => Profunctor p => p [ | v ] {}
untold = lcmap (const {}) identity
