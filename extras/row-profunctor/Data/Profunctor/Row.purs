-- | The algebra of **row profunctors**: profunctors whose two sides are
-- | records or variants over rows, with one merge per shape.
-- |
-- | ## Shapes
-- |
-- | A `Record` (`{|a}`) holds **every field at once**; a `Variant`
-- | (`[|a]`) holds **one case at a time**. A field's or a case's name is
-- | its **label**. A **component** is a `p a b`, fed `a` and emitting
-- | `b`. A record or a variant on each side gives four **shapes**, each
-- | written with the two brackets between a component's rows, its
-- | input's closing bracket and its output's opening one: `}[` is the
-- | shape of `p { | a } [ | b ]`. `}{` and `][` are the **diagonals**;
-- | `}[` and `]{` are **mixed**.
-- |
-- | ```
-- | shape  type         class             merge             block module
-- | -----  -----------  ----------------  ----------------  ---------------------
-- | }{     p {|a} {|b}  RecordToRecord    recordToRecord    Row.RecordToRecord
-- | }[     p {|a} [|b]  RecordToVariant   recordToVariant   Row.RecordToVariant
-- | ][     p [|a] [|b]  VariantToVariant  variantToVariant  Row.VariantToVariant
-- | ]{     p [|a] {|b}  VariantToRecord   variantToRecord   Row.VariantToRecord
-- | ```
-- |
-- | Each class has one member, its shape's merge, and `Profunctor` alone
-- | above it. The module beside it reads the shape in full and holds its
-- | qualified-`do` block.
-- |
-- | ## The merge
-- |
-- | A **merge** combines two **operands** of one shape into a component
-- | of that shape. Each of its two sides is **shared** (one row, common
-- | to both operands and to the merge) or **owned** (split into disjoint
-- | parts, one per operand). Which it is, the side decides alone, by the
-- | kind of its row and where it stands:
-- |
-- | ```
-- | side            is      because
-- | --------------  ------  -------------------------------------------------
-- | record input    shared  a record is copied: every operand is fed it whole
-- | variant input   owned   a case has one operand answering it
-- | record output   owned   a row is put together from each operand's fields
-- | variant output  shared  an emitted case is a case of any wider row
-- | ```
-- |
-- | A shape is an input and an output, so its merge is the two halves
-- | together, neither depending on the other:
-- |
-- | ```
-- | shape  in           out           on a carrier in time
-- | -----  -----------  ------------  --------------------
-- | }{     shared       fields owned  broadcast, gate
-- | }[     shared       shared        broadcast, pass
-- | ][     cases owned  shared        dispatch, pass
-- | ]{     cases owned  fields owned  dispatch, gate
-- | ```
-- |
-- | A shared input is **broadcast**, fed whole to both operands, and an
-- | owned one **dispatched**, each case to the operand owning it. A
-- | shared output **passes** each emission on as it is, and an owned one
-- | is a **gate**: it keeps what each operand last gave and emits the
-- | row whole, once every field has been heard from.
-- |
-- | The two mixed shapes are the two extremes. At `}[` nothing is owned:
-- | both operands are typed at one output row, and the shape's `do`
-- | block widens each to the cases of both (`Union`). At `]{` everything
-- | is: an operand owns its cases and its fields, one operand is fed,
-- | and what it gives leaves beside what the other gave last. Two
-- | components fed their own cases and each emitting the same row have
-- | no merge, since both would own every field; their cases are made
-- | one before they reach `]{`.
-- |
-- | ## The tensor law
-- |
-- | A merge is a tensor on an owned side and uses a free map on a shared
-- | one: `a → a × a`, which copies a record fed, and `b + b → b`, which
-- | forgets which operand emitted.
-- |
-- | ```
-- | shape  strength: p a b ->  merge of p a b and p c d
-- | -----  -----------------  ----------------------------
-- | }{     p (a × c) (b × c)  p a (b × d), where a = c
-- | }[     p (a × c) (b + c)  p a b, where a = c and b = d
-- | ][     p (a + c) (b + c)  p (a + c) b, where b = d
-- | ]{     p (a + c) (b × c)  p (a + c) (b × d)
-- | ```
-- |
-- | A shape's **strength** lifts a component beside a carried `c`, as
-- | `Strong`'s `first :: p a b -> p (Tuple a c) (Tuple b c)` does. The
-- | ecosystem has a class for the diagonals' only (`Strong`, `Choice`);
-- | here no shape has one, and a strength is written over its merge
-- | (*The residual operand*). The `]{` merge is its strength's type with
-- | a second component where the carried `c` stood.
-- |
-- | At `}[` **time** decides which operand answers, and at `]{` time
-- | supplies the fields of the operand not fed. Both mixed merges need a
-- | carrier in time, and a `p` without one has no instance.
-- |
-- | ## The unit
-- |
-- | No merge has a unit of its own: no class member, and no word here.
-- | Where a profunctor is also a zero profunctor
-- | (`Data.Profunctor.Zero`), its `zeroArrow`, fed anything and emitting
-- | nothing, is the unit operand of every merge, on either hand:
-- | `merge f zeroArrow ≈ f ≈ merge zeroArrow f`. Its type there is open
-- | where the side is shared and empty where it is owned:
-- |
-- | ```
-- | }{   p { | i } {}           }[   p { | i } [ | o ]
-- | ][   p [] [ | o ]           ]{   p [] {}
-- | ```
-- |
-- | It owns nothing and says nothing, so the merge beside it is the
-- | other operand. `identity` is no unit: at the empty row it emits
-- | where the zero does not, and from a record into a variant there is
-- | none.
-- |
-- | ## The residual operand
-- |
-- | A merge that owns a side has a **residual operand**: `identity`,
-- | with the merge's row as it is on a shared side and under one label
-- | on an owned one. The label is all it adds, and it says what its
-- | payload is: `fed`, the whole row fed, on the output of a merge fed a
-- | record; `rest`, what the component beside it does not own, at a
-- | merge fed a variant.
-- |
-- | ```
-- | shape  residual operand                           its type
-- | -----  -----------------------------------------  -----------------------------
-- | }{     toField @"fed" identity                    p { | i } { fed :: { | i } }
-- | }[     none: nothing is owned
-- | ][     atCase @"rest" identity                    p [ rest :: [ | o ] ] [ | o ]
-- | ]{     toField @"rest" (atCase @"rest" identity)  p [ rest :: c ] { rest :: c }
-- | ```
-- |
-- | It has no name of its own and is written so where it is used:
-- | `toField` on an owned output, `atCase` on an owned input, both at
-- | `]{`. No merge owns a record input or a variant output, so `atField`
-- | and `toCase` are no residual's.
-- |
-- | Beside it a component is its shape's strength: `merge f residual` is
-- | `Strong`'s `first f` at `}{`, `Choice`'s `left f` at `][`, and at
-- | `]{` the strength of the table above, a case of `f` answered with
-- | its fields beside the `rest` last fed, kept by the gate. At `}[`,
-- | with no residual, the strength is the merge of `f` and `toCase
-- | @"fed" identity`, a case of the shared row like any other
-- | operand's: every row fed leaves as the case `fed`, every emission
-- | of `f` as its own.
-- |
-- | ## The words
-- |
-- | At one label a record and a variant are both their payload. Six
-- | words use that: on the input side, on the output side, and on both
-- | with the rest of the row carried past.
-- |
-- | ```
-- |           input side  output side  both sides, rest carried
-- | --------  ----------  -----------  ------------------------
-- | records   atField     toField      focusField
-- | variants  atCase      toCase       focusCase
-- | ```
-- |
-- | The one-sided four are maps (`lcmap`, `rmap`) and need `Profunctor`
-- | alone. A focus is its diagonal's merge beside the residual operand,
-- | so it asks for `Category`, where `identity` comes from; at the
-- | closed singleton it is its two halves, `focusField @l ≈ toField @l
-- | <<< atField @l`, and likewise over cases.
-- |
-- | Three more words, each over a merge:
-- |
-- | ```
-- | word            shape  what it is
-- | --------------  -----  -----------------------------------------------------
-- | beside          }{     a component merged with the residual operand: its
-- |                        output under `focus`, the row last fed under `fed`
-- | distributed @l  }[     every emitted case leaves as the row fed with its
-- |                        payload under field `l`: `beside`, and a function
-- | dropped @l      ]{     the operand owning case `l` and no field
-- | ```
-- |
-- | An `Ocular` is a wrapper at every type, `forall a b. p a b -> p a b`;
-- | its law is stated where it is defined, below.
-- |
-- | ## What is deliberately not here
-- |
-- | A component is typed at one row, so no word narrows its input or
-- | widens its output, and there is no coercion: a sub-row a component
-- | should see is nested in its row. There is no strength class and no
-- | co-strength: a strength is its merge beside the residual operand,
-- | and what a loop would hide is a field of the row. There is no merge
-- | of components that each emit the whole of one type (the fanin,
-- | `|||`): an owned output has one producer per field.
-- |
-- | ## Definiteness
-- |
-- | A record is more definite with more fields, a variant with fewer
-- | cases. Every diagonal word is in one of three cells: it **passes**
-- | the row (emits the row it is fed), **refines** it (emits it more
-- | definite) or **replaces** it (emits a new row stated in terms of the
-- | old). Along a diagonal, composition refines a row and a merge
-- | re-presents it: a merge beside the residual operand refines, a bare
-- | merge replaces.
-- |
-- | ## The laws
-- |
-- | Read off the shapes alone, a record holding every field at once and
-- | a variant one case at a time: two constrain components, four
-- | constrain merges. A **script** interleaves feeds (a row at a record
-- | input, a case at a variant input) and operands' own emissions; a
-- | **step** is one feed or one emission and everything it causes
-- | synchronously. `≈` is equal emissions of the component under every
-- | script, up to stutter at a record output; `⊑` is "emits a
-- | subsequence of".
-- |
-- |   1. **Repetition.** `feed x ; feed x ≈ feed x`.
-- |   2. **Answer.** Every `feed x` is answered within its step by one
-- |      whole row.
-- |   3. **Symmetry and associativity**, with `merge w zeroArrow ≈ w`
-- |      where `p` has a zero.
-- |   4. **Projection.** Each operand is fed exactly its part of the
-- |      merge's input, and counts only at its own labels.
-- |   5. **Preservation.** A merge of operands keeping 1 and 2 keeps them.
-- |   6. **Monotonicity.** `w1 ⊑ w1'` implies `merge w1 w2 ⊑ merge w1' w2`.
-- |
-- | ```
-- |                 }{                }[              ][          ]{
-- | --------------  ----------------  --------------  ----------  -------------------
-- | 1 repetition    owed              nothing owed    —           —
-- | 2 answer        a row, once       nothing owed    —           a row, at most once
-- | 3 symmetry,     the same at every shape
-- |   associativity
-- | 4 projection    whole row         whole row       own cases   own cases
-- | 5 preservation  of 1 and 2        vacuous         vacuous     no torn row
-- | 6 monotonicity  the same at every shape
-- | ```
-- |
-- | What a `}[` component emits on a feed is its own protocol, not a
-- | law. Each shape module reads the laws in full.
-- |
-- | ## The constraint vocabulary
-- |
-- | A merge's signature is one row variable on a shared side and one
-- | class on an owned side, the same class whichever side it is. A
-- | shared side is the same row on both operands and on the merge, so it
-- | is written as one variable and needs no class: `recordToRecord ::
-- | p { | i } { | o1 } -> p { | i } { | o2 } -> p { | i } { | o }`. An
-- | owned side is three rows, each operand's part and their whole,
-- | related by `Owned`: the parts have no label in common, and the whole
-- | is their union. Its one member is each part's labels as strings
-- | (`ownedLabels`), by which an instance dispatches a case and puts a
-- | row together. The other classes exported here are its evidence: the
-- | walk that finds a label owned twice and names it in the error
-- | (`DisjointLabels`, `LabelAbsent`, `LabelAbsentK`, `LabelsDoc`).
module Data.Profunctor.Row
  ( class Owned
  , ownedLabels
  , class DisjointLabels
  , class LabelsDoc
  , class LabelAbsent
  , class LabelAbsentK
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
  , beside
  , focusField
  , focusCase
  , distributed
  , dropped
  , class Distributed
  , Ocular
  )
  where

import Prelude (class Category, const, identity, ($), (<<<))

import Data.Profunctor (class Profunctor, lcmap, rmap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (case_, inj, on)
import Data.Array (fromFoldable)
import Data.Variant.Internal (class RowLabels, VariantRep(..), rowLabels)
import Prim.Ordering (Ordering, LT, EQ, GT)
import Prim.Row (class Cons, class Union) as Row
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
              (Text "On an owned merge side each label belongs to exactly one operand: every record-output field has ONE producer, every variant-input case has ONE operand answering it.")
              (Text "Look for the label written twice in this `do` block.")))
      )
  ) => LabelAbsentK EQ l rest own other
instance LabelAbsent l rest own other => LabelAbsentK LT l rest own other
instance LabelAbsent l rest own other => LabelAbsentK GT l rest own other

-- =====================================================================
-- The owned merge side: one class
-- =====================================================================
--
-- A word typed at rows it cannot inspect (a `do` block's `bind`, a word
-- written over a merge) holds the class and hands its merge exactly
-- those rows, so the solver answers with the word's own constraint and
-- never opens the instance.

-- | An **owned** side of a merge, a variant input or a record output:
-- | three rows, each operand's part and their whole, the parts with no
-- | label in common and the whole their union. Every case has exactly
-- | one operand answering it, every field exactly one producer. Its one
-- | member is each part's labels (`ownedLabels @r1 @r2 @r`), by which an instance
-- | tells the parts apart at run time: a case of the whole is routed to
-- | the operand owning its tag, and a row is put together from each
-- | operand's own fields, read by label. A record's type never
-- | guarantees that its runtime object carries only the declared labels:
-- | a shared input is fed whole to every operand, so one that passes its
-- | input on emits every field of the whole while typed at its own part.
-- | Reading by label keeps a stale copy of a sibling's field from
-- | shadowing the sibling's own.
class Owned :: Row Type -> Row Type -> Row Type -> Constraint
class Owned r1 r2 r where
  ownedLabels :: { first :: Array String, second :: Array String }

instance
  ( RowToList r1 r1l
  , RowToList r2 r2l
  , DisjointLabels r1l r2l r1l r2l
  , Row.Union r1 r2 r
  , RowLabels r1l
  , RowLabels r2l
  ) => Owned r1 r2 r where
  ownedLabels = { first: fromFoldable (rowLabels (Proxy @r1l)), second: fromFoldable (rowLabels (Proxy @r2l)) }

-- =====================================================================
-- The four merges
-- =====================================================================

-- | The `}{` merge: input shared, fields owned. Both operands are fed
-- | the row, and the row emitted is put together from each operand's
-- | own fields. Its unit operand, where `p` has a zero, is `zeroArrow ::
-- | p { | i } {}`.
class Profunctor p <= RecordToRecord p where
  recordToRecord
    :: forall i o1 o2 o
     . Owned o1 o2 o
    => p { | i } { | o1 }
    -> p { | i } { | o2 }
    -> p { | i } { | o }

-- | The `}[` merge: both sides shared. Every operand is fed the whole
-- | row and each emission is passed on: a record is copied, and a
-- | variant widens freely on the output side, so every operand is typed
-- | at the merged row and nothing is owned. Its unit operand, where `p`
-- | has a zero, is `zeroArrow :: p { | i } [ | o ]`.
class Profunctor p <= RecordToVariant p where
  recordToVariant
    :: forall i o
     . p { | i } [ | o ]
    -> p { | i } [ | o ]
    -> p { | i } [ | o ]

-- | The `][` merge: cases owned, output shared. A case reaches the one
-- | operand owning it, and each emission is passed on. Its unit operand,
-- | where `p` has a zero, is `zeroArrow :: p [] [ | o ]`.
class Profunctor p <= VariantToVariant p where
  variantToVariant
    :: forall i1 i2 i o
     . Owned i1 i2 i
    => p [ | i1 ] [ | o ]
    -> p [ | i2 ] [ | o ]
    -> p [ | i ] [ | o ]

-- | The `]{` merge: cases owned, fields owned. A case reaches the one
-- | operand owning it, and what that operand emits is its own fields of
-- | the merged row, kept beside the other operand's: the row leaves
-- | whole once every field has been heard from. A `p` with no memory
-- | between cases has no instance. Its unit operand, where `p` has a
-- | zero, is `zeroArrow :: p [] {}`.
class Profunctor p <= VariantToRecord p where
  variantToRecord
    :: forall i1 i2 i o1 o2 o
     . Owned i1 i2 i
    => Owned o1 o2 o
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
-- Words over a merge: `beside`, the focuses, `distributed`; and `dropped`
-- =====================================================================

-- | A component **beside** the row it is fed (`}{`): the merge of the
-- | component with the residual operand, its output under `focus` and
-- | the row last fed under `fed`. It is the strength with nothing yet
-- | decided about how the two are put together, which each word over it
-- | says: `focusField` sets the output at a field, `distributed` writes
-- | it into the row, and a word that wants only the row reads `fed`.
-- | Laws, the merge's: a feed is answered when the component answers it,
-- | with the row fed; an emission between feeds leaves with the row last
-- | fed; one before any feed is withheld.
beside :: forall p i b. Category p => RecordToRecord p => p { | i } b -> p { | i } { focus :: b, fed :: { | i } }
beside w = recordToRecord (toField @"focus" w) (toField @"fed" identity)

-- | The strength at one label: a component over field `l`'s value lifted
-- | to the whole row, every other field carried past it — the merge of
-- | the component, reading `l` and owning a field of its own, with
-- | `identity` owning the fed row, the two re-joined by setting `l`. Its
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
focusField w = rmap (\o -> Record.set (Proxy @l) o.focus o.fed) (beside (atField @l w))

-- | The strength at one case: a component over case `l`'s payload lifted
-- | to the whole row, every other case passed by — the merge of the
-- | component, owning `l` and answering as `l`, with `identity` owning every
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

-- | **Every case nested in the row fed** (`}[`), the record strength at
-- | this shape: each case the component emits leaves under its own
-- | label, carrying the row the component was last fed with the case's
-- | payload under field `l`. The cases are read off the component's row,
-- | so its one label is the field's. It is the record merge of the
-- | component with `identity`, the fed row riding beside the component
-- | into its case; a case emitted before any feed is withheld, the
-- | merge's.
distributed
  :: forall @l p r v vl w
   . IsSymbol l
  => RowToList v vl
  => Distributed l r vl w
  => Category p
  => RecordToRecord p
  => p { | r } [ | v ]
  -> p { | r } [ | w ]
distributed source = rmap (\o -> distribute o.fed o.focus) (beside source)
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
