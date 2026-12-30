-- | **Row profunctors**: profunctors whose two sides are each a record
-- | or a variant over a row, and the one merge each of the four shapes
-- | has.
-- |
-- | ## Shapes
-- |
-- | A record `{ | a }` is the product of its row, every **field** at
-- | once; a variant `[ | a ]` is its sum, one **case** at a time. A
-- | field's or a case's name is its **label**. A **component** is a
-- | `p a b`, fed `a` and emitting `b`. Its **shape** is the kind of each
-- | side, written with the two brackets between its rows: `}[` is the
-- | shape of `p { | a } [ | b ]`. `}{` and `][` are the **diagonals**,
-- | `}[` and `]{` the **mixed** shapes.
-- |
-- | ## The merge
-- |
-- | A **merge** makes one component of two **operands** of its shape. On
-- | each side the merge's row stands to the operands' in one of two
-- | ways. The side is **shared** when all three are one row, and
-- | **disjoint** when the merge's row is the disjoint union of the
-- | operands', `r = r₁ ⊔ r₂`, each operand's row its **part**. The side
-- | decides which, by its kind and its position alone:
-- |
-- | ```
-- | side            is        because
-- | --------------  --------  -------------------------------------------
-- | record input    shared    a product has a diagonal, a → a × a
-- | variant input   disjoint  a map out of a sum is one out of each summand
-- | record output   disjoint  a map into a product is one into each factor
-- | variant output  shared    a sum has a codiagonal, b + b → b
-- | ```
-- |
-- | So each shape has exactly one merge, its input's half with its
-- | output's:
-- |
-- | ```
-- | shape  class             merge             input     output    block module
-- | -----  ----------------  ----------------  --------  --------  --------------------
-- | }{     RecordToRecord    recordToRecord    shared    disjoint  Row.RecordToRecord
-- | }[     RecordToVariant   recordToVariant   shared    shared    Row.RecordToVariant
-- | ][     VariantToVariant  variantToVariant  disjoint  shared    Row.VariantToVariant
-- | ]{     VariantToRecord   variantToRecord   disjoint  disjoint  Row.VariantToRecord
-- | ```
-- |
-- | Each class has one member, its merge, and `Profunctor` alone above
-- | it; the block module is the merge's qualified `do`.
-- |
-- | What a side is says what its merge does there. A shared input is
-- | **broadcast**: both operands are fed the row. A disjoint input is
-- | **dispatched**: a case is fed to the operand whose part holds its
-- | label. A shared output is **passed**: each emission leaves as it
-- | is. A disjoint output is a **gate**: it keeps the fields each
-- | operand last gave and emits the row whole, once every field has
-- | been given. Both mixed merges need a `p` that lives in time, and one
-- | that does not has no instance: at `}[` time decides which operand
-- | emits, at `]{` it supplies the fields of the operand not fed.
-- |
-- | ## The tensor law
-- |
-- | A merge is a tensor on a disjoint side, the product of the parts at
-- | a record and their sum at a variant, and a free map on a shared
-- | one, the diagonal at a record and the codiagonal at a variant. On
-- | bare types, for operands `p a b` and `p c d`:
-- |
-- | ```
-- | }{   p a (b × d)         a = c
-- | }[   p a b               a = c, b = d
-- | ][   p (a + c) b         b = d
-- | ]{   p (a + c) (b × d)
-- | ```
-- |
-- | Operands that are each fed their part of the cases and all emit one
-- | row have no merge (the fanin, `|||`): a record output is disjoint.
-- |
-- | ## The unit
-- |
-- | No merge has a unit of its own. Where `p` has a zero
-- | (`Data.Profunctor.Zero`), `none`, fed anything and emitting
-- | nothing, is the unit operand of every merge on either hand: `merge f
-- | none ≈ f ≈ merge none f`. The empty row is the unit of the
-- | disjoint union, so the zero stands at any row on a shared side and
-- | at the empty one on a disjoint side:
-- |
-- | ```
-- | }{   p { | i } {}           }[   p { | i } [ | o ]
-- | ][   p [] [ | o ]           ]{   p [] {}
-- | ```
-- |
-- | `identity` is no unit: at the empty row it emits where the zero does
-- | not, and from a record into a variant there is none.
-- |
-- | ## The residual operand
-- |
-- | A shape's **strength** lifts a component beside a carried `c`, as
-- | `Strong`'s `first :: p a b -> p (Tuple a c) (Tuple b c)` does. No
-- | shape has a class for it: a strength is the merge of the component
-- | with the **residual operand**, which is `identity` with the merge's
-- | row as it is on a shared side and under one label on a disjoint
-- | one. The label says what the payload is: `fed`, the row fed, or
-- | `rest`, the cases that are not the component's.
-- |
-- | ```
-- | shape  strength of p a b  the merge of f with
-- | -----  -----------------  -----------------------------------------
-- | }{     p (a × c) (b × c)  toField @"fed" identity
-- | ][     p (a + c) (b + c)  atCase @"rest" identity
-- | ]{     p (a + c) (b × c)  toField @"rest" (atCase @"rest" identity)
-- | }[     p (a × c) (b + c)  toCase @"fed" identity
-- | ```
-- |
-- | At `}{` this is `Strong`'s `first`, at `][` `Choice`'s `left`. At
-- | `}[` no side is disjoint, so there is no residual operand: the row
-- | fed leaves as the case `fed`, an operand like any other. The
-- | residual operand has no name of its own and is written so where it
-- | is used.
-- |
-- | ## The words
-- |
-- | At one label a record and a variant are both their payload. Six
-- | words use that:
-- |
-- | ```
-- |           input side  output side  both sides, the rest carried
-- | --------  ----------  -----------  ----------------------------
-- | records   atField     toField      focusField
-- | variants  atCase      toCase       focusCase
-- | ```
-- |
-- | The one-sided four are a projection or an injection under `lcmap`
-- | or `rmap`, and need `Profunctor` alone. A focus is its diagonal's
-- | strength at one label, so it asks for `Category`, where `identity`
-- | comes from. Law: at the closed singleton a focus is its two halves,
-- | `focusField @l ≈ toField @l <<< atField @l`, and likewise over
-- | cases.
-- |
-- | No word narrows a component's input or widens its output: a
-- | component is typed at one row, and a sub-row it should see is
-- | nested in that row. There is no co-strength: what a loop would hide
-- | is a field of the row.
-- |
-- | ## Definiteness
-- |
-- | A record is more definite with more fields, a variant with fewer
-- | cases. A diagonal word **passes** the row (emits the row it is
-- | fed), **refines** it (emits it more definite) or **replaces** it
-- | (emits a new row stated in terms of the old). Composition along a
-- | diagonal refines; a strength refines; a bare merge replaces.
-- |
-- | ## The laws
-- |
-- | They follow from the shapes alone, a record holding every field at
-- | once and a variant one case at a time. A **script** interleaves
-- | feeds (a row at a record input, a case at a variant input) and
-- | operands' own emissions; a **step** is one feed or one emission and
-- | everything it causes synchronously. `≈` is equal emissions under
-- | every script, up to stutter at a record output; `⊑` is "emits a
-- | subsequence of". Two laws are a component's, four a merge's:
-- |
-- |   1. **Repetition.** `feed x ; feed x ≈ feed x`.
-- |   2. **Answer.** Every `feed x` is answered within its step by one
-- |      whole row.
-- |   3. **Symmetry and associativity**, with `merge w none ≈ w`
-- |      where `p` has a zero.
-- |   4. **Projection.** Each operand is fed exactly its part of the
-- |      merge's input, and counts only at the labels of its part of
-- |      the output.
-- |   5. **Preservation.** A merge of operands keeping 1 and 2 keeps them.
-- |   6. **Monotonicity.** `w1 ⊑ w1'` implies `merge w1 w2 ⊑ merge w1' w2`.
-- |
-- | Law 1 is owed where both sides are records, law 2 at a record
-- | output. Laws 3 and 6 read the same at every shape.
-- |
-- | ```
-- |                 }{              }[            ][        ]{
-- | --------------  --------------  ------------  --------  -------------------
-- | 1 repetition    owed            nothing owed  —         —
-- | 2 answer        a row, once     nothing owed  —         a row, at most once
-- | 4 projection    whole row       whole row     its part  its part
-- | 5 preservation  of 1 and 2      vacuous       vacuous   no torn row
-- | ```
-- |
-- | **At `}{`** the merge is the pairing `⟨f, g⟩` of the product. A
-- | feed sets what a component holds and never accumulates, so a row
-- | may be fed again freely (1). Every feed is answered within its step
-- | by at least one emission, all equal to the step's last (2). A
-- | component that goes through a variant (`}[ >>> ][ >>> ]{`) is `}{`
-- | by type and answers no feed; it owes only that what it emits is a
-- | whole row. Every feed reaches each operand whole and nothing else
-- | does, and an operand's emission is trimmed to the labels of its
-- | part, whatever its runtime object carries beyond them (4). A merge
-- | answers a feed once, with the union of both answers, and completes
-- | an emission of one operand between feeds from what the other last
-- | gave: no row leaves torn (5).
-- |
-- | **At `}[`** a variant output has no current value, so nothing is
-- | owed for a feed, new or repeated (1, 2): what a component emits on
-- | a feed, and what an emission carries, is its own protocol. Every
-- | feed reaches each operand whole, and nothing is trimmed, since a
-- | variant carries its one label (4). Operands answering no feed make
-- | a merge answering none (5). The zero is what an absent component of
-- | this shape is; routing the input away from a component is not its
-- | absence, since its own emissions stay connected.
-- |
-- | **At `][`** the merge is the copairing `[f, g]` of the coproduct. A
-- | case is dispatched to one operand and `≈` counts every case fed, so
-- | a component may answer at once, later or never (1, 2). A case
-- | reaches the operand whose part holds its label and no other;
-- | nothing is trimmed, so two operands may emit the same case (4).
-- |
-- | **At `]{`** an operand is a fold of its cases into its fields: fed
-- | a case, it emits what its fields are next. The merge gives it no
-- | first value, so the row is withheld until every operand has
-- | emitted, and a merge whose row is owed from the start has operands
-- | that say their first value themselves. A case fed is answered with
-- | at most one row, at the end of its step: when the operand fed has a
-- | field, emitted within the step, and every field has been given
-- | (2). The input is dispatched as at `][` and the output trimmed as
-- | at `}{` (4). A row leaves only whole, each field as its operand
-- | last gave it (5).
-- |
-- | ## Signatures
-- |
-- | A shared side is one row variable, repeated on both operands and on
-- | the merge, and needs no class. A disjoint side is three row
-- | variables related by `DisjointUnion r₁ r₂ r`, the same class at a
-- | variant input and at a record output:
-- |
-- | ```
-- | recordToRecord :: DisjointUnion o1 o2 o => p { | i } { | o1 } -> p { | i } { | o2 } -> p { | i } { | o }
-- | ```
-- |
-- | Its member `partLabels` is each part's labels as strings, by which
-- | an instance dispatches a case and puts a row together. Two parts
-- | with a label in common fail to compile with an error that names the
-- | label; the two other classes exported here, `DisjointLabels` and
-- | `LabelAbsent`, are that check.
module Data.Profunctor.Row
  ( class DisjointUnion
  , partLabels
  , class DisjointLabels
  , class LabelAbsent
  , class RecordToRecord
  , recordToRecord
  , class RecordToVariant
  , recordToVariant
  , class VariantToVariant
  , variantToVariant
  , class VariantToRecord
  , variantToRecord
  , atField
  , toField
  , atCase
  , toCase
  , focusField
  , focusCase
  )
  where

import Prelude (class Category, identity, ($), (<<<))

import Data.Profunctor (class Profunctor, lcmap, rmap)
import Data.Symbol (class IsSymbol)
import Data.Variant (case_, inj, on)
import Data.Array (fromFoldable)
import Data.Variant.Internal (class RowLabels, rowLabels)
import Prim.Row (class Cons, class Union) as Row
import Prim.RowList (class RowToList, RowList)
import Prim.RowList (Cons, Nil) as RL
import Prim.TypeError (class Fail, Above, Beside, Text)
import Record (get, insert, set) as Record
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

-- =====================================================================
-- The named failure of a disjoint side
-- =====================================================================
--
-- Two parts with a label in common is a wrong program, and it fails by
-- name: each label of the first part is looked for among the second's,
-- and where it is found the error says which label it is.

-- | No label of the first list is among the second's.
class DisjointLabels :: forall k1 k2. RowList k1 -> RowList k2 -> Constraint
class DisjointLabels labels others

instance DisjointLabels RL.Nil others
instance (LabelAbsent l others, DisjointLabels rest others) => DisjointLabels (RL.Cons l a rest) others

-- | Label `l` is not among the list's: nothing to find in an empty
-- | list, the named failure where the list begins with `l`, and
-- | otherwise the same question of the rest.
class LabelAbsent :: forall k. Symbol -> RowList k -> Constraint
class LabelAbsent l others

instance LabelAbsent l RL.Nil
else instance
  Fail
    ( Above
        (Beside (Beside (Text "Two merge operands have the label \"") (Text l)) (Text "\"."))
        (Above
          (Text "On a disjoint merge side each label is in exactly one operand's part: every record-output field has ONE producer, every variant-input case has ONE operand answering it.")
          (Text "Look for the label written twice in this `do` block."))
    ) =>
  LabelAbsent l (RL.Cons l a rest)
else instance LabelAbsent l rest => LabelAbsent l (RL.Cons other a rest)

-- =====================================================================
-- The disjoint union of rows: one class
-- =====================================================================
--
-- A word typed at rows it cannot inspect (a `do` block's `bind`, a word
-- written over a merge) holds the class and hands its merge exactly
-- those rows, so the solver answers with the word's own constraint and
-- never opens the instance.

-- | The **disjoint union** of two rows, `r = r1 ⊔ r2`: the two **parts**
-- | have no label in common and `r` is their union. It is what a
-- | disjoint side of a merge asks, a variant input or a record output:
-- | every case is in one operand's part, every field in one operand's.
-- | Its one member is each part's labels (`partLabels @r1 @r2 @r`), by
-- | which an instance tells the parts apart at run time: a case of the
-- | whole is routed to the operand whose part holds its label, and a
-- | row is put together from each operand's fields, read by label. A
-- | record's type never guarantees that its runtime object carries only
-- | the declared labels: a shared input is fed whole to every operand,
-- | so one that passes its input on emits every field of the whole while
-- | typed at its part. Reading by label keeps a stale copy of a
-- | sibling's field from shadowing the sibling's.
class DisjointUnion :: Row Type -> Row Type -> Row Type -> Constraint
class DisjointUnion r1 r2 r where
  partLabels :: { first :: Array String, second :: Array String }

instance
  ( RowToList r1 r1l
  , RowToList r2 r2l
  , DisjointLabels r1l r2l
  , Row.Union r1 r2 r
  , RowLabels r1l
  , RowLabels r2l
  ) => DisjointUnion r1 r2 r where
  partLabels = { first: fromFoldable (rowLabels (Proxy @r1l)), second: fromFoldable (rowLabels (Proxy @r2l)) }

-- =====================================================================
-- The four merges
-- =====================================================================

-- | The `}{` merge: input shared, output disjoint. Both operands are fed
-- | the row, and the row emitted is put together from each operand's
-- | own fields. Its unit operand, where `p` has a zero, is `none ::
-- | p { | i } {}`.
class Profunctor p <= RecordToRecord p where
  recordToRecord
    :: forall i o1 o2 o
     . DisjointUnion o1 o2 o
    => p { | i } { | o1 }
    -> p { | i } { | o2 }
    -> p { | i } { | o }

-- | The `}[` merge: both sides shared. Every operand is fed the whole
-- | row and each emission is passed on: a record is copied, and a
-- | variant widens freely on the output side, so every operand is typed
-- | at the merged row and no side is disjoint. Its unit operand, where `p`
-- | has a zero, is `none :: p { | i } [ | o ]`.
class Profunctor p <= RecordToVariant p where
  recordToVariant
    :: forall i o
     . p { | i } [ | o ]
    -> p { | i } [ | o ]
    -> p { | i } [ | o ]

-- | The `][` merge: input disjoint, output shared. A case reaches the one
-- | operand whose part holds it, and each emission is passed on. Its unit operand,
-- | where `p` has a zero, is `none :: p [] [ | o ]`.
class Profunctor p <= VariantToVariant p where
  variantToVariant
    :: forall i1 i2 i o
     . DisjointUnion i1 i2 i
    => p [ | i1 ] [ | o ]
    -> p [ | i2 ] [ | o ]
    -> p [ | i ] [ | o ]

-- | The `]{` merge: input disjoint, output disjoint. A case reaches the one
-- | operand whose part holds it, and what that operand emits is its fields of
-- | the merged row, kept beside the other operand's: the row leaves
-- | whole once every field has been heard from. A `p` with no memory
-- | between cases has no instance. Its unit operand, where `p` has a
-- | zero, is `none :: p [] {}`.
class Profunctor p <= VariantToRecord p where
  variantToRecord
    :: forall i1 i2 i o1 o2 o
     . DisjointUnion i1 i2 i
    => DisjointUnion o1 o2 o
    => p [ | i1 ] { | o1 }
    -> p [ | i2 ] { | o2 }
    -> p [ | i ] { | o }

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
-- The focuses: a diagonal's merge beside its residual operand
-- =====================================================================

-- | The strength at one label: a component over field `l`'s value lifted
-- | to the whole row, every other field carried past it — the merge of
-- | the component, reading `l` and giving the field `focus`, with
-- | `identity` giving the row fed under `fed`, the two re-joined by setting `l`. Its
-- | emission is the merge's: a feed is answered when the component answers
-- | it, and an emission between feeds leaves with the row last fed. Law:
-- | at the closed singleton `focusField @l ≈ toField @l <<< atField @l`.
focusField
  :: forall @l p a a' b r r'
   . Category p
  => RecordToRecord p
  => IsSymbol l
  => Row.Cons l a b r
  => Row.Cons l a' b r'
  => p a a'
  -> p { | r } { | r' }
focusField w = rmap (\o -> Record.set (Proxy @l) o.focus o.fed) $ recordToRecord
  (toField @"focus" (atField @l w))
  (toField @"fed" identity)

-- | The strength at one case: a component over case `l`'s payload lifted
-- | to the whole row, every other case passed by — the merge of the
-- | component, taking `l` and answering as `l`, with `identity` taking every
-- | other case, coerced into the output row (`Cons l a' b v'` places `b`
-- | there; `expand` would need the `Union` the two `Cons` imply). Law: at
-- | the closed singleton `focusCase @l ≈ toCase @l <<< atCase @l`.
focusCase
  :: forall @l p a a' b v v'
   . Category p
  => VariantToVariant p
  => IsSymbol l
  => Row.Cons l a b v
  => Row.Cons l a' b v'
  => p a a'
  -> p [ | v ] [ | v' ]
focusCase w = lcmap (on (Proxy @l) (inj (Proxy @"focus")) (inj (Proxy @"rest") <<< unsafeCoerce)) $ variantToVariant
  (atCase @"focus" (rmap (inj (Proxy @l)) w))
  (atCase @"rest" identity)
