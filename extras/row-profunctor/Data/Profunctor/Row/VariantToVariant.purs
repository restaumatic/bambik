-- | `Variant → Variant` (`][`) row profunctors. Three structures meet
-- | at this shape, each built on the one before:
-- |
-- |   * **`Category`** — `identity`, passing every case,
-- |     and `>>>`. A superclass of the merge.
-- |   * **The merge**, `VariantToVariant`: two components side by side,
-- |     each owning its cases of the input, both answering in one shared
-- |     output row — the copairing `[f, g]` of the coproduct, written as a
-- |     `VariantToVariant.do` block (`bind`/`discard`).
-- |   * **The strength** (`Choice`'s `left`): a component acting on some
-- |     cases, every other case passed by. Here it is the merge with `identity` as its
-- |     residual operand, `identity` owning every case `f` does not:
-- |     `variantToVariant f identity ≈ left f` under the codiagonal (both
-- |     sides leave as the one row). `identity` at zero labels is the
-- |     merge's unit (`variantToVariantUnit`: with no other case,
-- |     `≈ f`), and at one label its residual operand
-- |     (`variantToVariantResidual`).
-- |
-- | The strength at row granularity needs no word of its own, as at
-- | `}{`: it is the merge written with `identity`, `variantToVariant f
-- | identity`, `f` handed its cases and every other case emitted
-- | unchanged (a case in both is a compile error); `PUI`'s
-- | `acknowledged` and `continued` are this form. The strength at one
-- | label is `focusCase`, written at a `p` with the merge rather
-- | than with `Choice`, which `PUI` does not instantiate: a component of
-- | one case's payload lifted to the whole row, as `focusField` lifts one
-- | field's, and at the closed singleton `focusCase @l ≈ toCase @l <<<
-- | atCase @l`. The class, the merge and the words are stated in
-- | `Data.Profunctor.Row`; this module is the shape's reading and its
-- | `do` form, `VariantToVariant.do`, which an application writes
-- | `OneOf.do`: one operand is fed, the one owning the case, and it
-- | answers. The co-strength `Cochoice` holds raw here and needs no row
-- | form.
-- |
-- | ## Laws at `][`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p [ | i ] [ | o ]` answers cases with
-- | cases; the merge is `m = variantToVariant w1 w2`, inputs owned
-- | (`OwnedCasesIn`: exactly one operand per case), outputs **one row**
-- | every operand is typed at — the **copairing** `[f, g] : A + B -> C`
-- | of the coproduct, as at `]{`; the shared row is one variable, as the
-- | `}{` merge's inputs are.
-- |
-- |   1–2. **Repetition, Answer** — not owed. A variant input is
-- |      dispatched to one owner and `≈` counts every case fed: a
-- |      component may forward once (`identity`), respond later (`PUI`'s
-- |      `action`) or never answer, and nothing coalesces two cases
-- |      — no `Eq` is ever needed. Emitting inside a feed here is a
-- |      response to a case fed; at `}[` the same emission would break
-- |      a component's own protocol (on `PUI`, arming), not a law.
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the operand's own cases: a feed of
-- |      case `l` reaches the one operand owning `l` and no other
-- |      (`DisjointLabels` makes a duplicated case a compile error naming
-- |      it), and nothing else reaches an operand. No trim: a variant
-- |      carries its one tag, so two operands may emit the same case,
-- |      forwarded unmarked.
-- |   5. **Preservation** — vacuous: nothing is owed at a variant input.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `variantToVariant w1 w2 ⊑ variantToVariant w1' w2`.
-- |
-- | On `PUI`: dispatch in, each emission passed on at once — no
-- | broadcast, no gate, nothing retained (`Applicative m` suffices; the
-- | one merge with neither feed obligation). `Cochoice`'s retraction holds raw here — `unleft (left
-- | g) = g` — the one shape where it does, which is why a loop at this
-- | shape would need no class of its own. Probes carry law and shape in
-- | test/Main.purs; 3, 4 and 6 run over every script to a bound in
-- | test/Exhaustive.purs.
-- |
-- | The shape keeps no pure word: a pure function of a case is
-- | applied where the case is consumed, on the component answering
-- | it, and a closed-singleton case wrap is `w # atCase @l # toCase @l'`.
-- | Its primitive components are an instance's: those that answer when
-- | an `Aff` does, at once where it is `pure` (`PUI`'s `action`), and
-- | those that wait on the host before answering. Over the latter an
-- | instance writes the strength at one case (`focusCase`), re-emitting
-- | the case with the row its content emitted or consuming it, and the
-- | merge beside `identity` (`acknowledged`, `continued`), the cases ending
-- | there or going on as the exit names. Either way such a component
-- | names only its own cases, and the merge beside it stays typed at
-- | exactly the cases that change the row fed next. Several `][`
-- | components are merged as they are, written `OneOf.do`.
module Data.Profunctor.Row.VariantToVariant
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedCasesIn, class VariantToVariant, variantToVariant)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o
   . VariantToVariant p
  => OwnedCasesIn i1 i2 i
  => p [ | i1 ] [ | o ]
  -> (p [ | i1 ] [ | o ] -> p [ | i2 ] [ | o ])
  -> p [ | i ] [ | o ]
bind first cont = variantToVariant first (cont first)

discard
  :: forall p i1 i2 i o
   . VariantToVariant p
  => OwnedCasesIn i1 i2 i
  => p [ | i1 ] [ | o ]
  -> (Unit -> p [ | i2 ] [ | o ])
  -> p [ | i ] [ | o ]
discard first cont = bind first (\_ -> cont unit)
