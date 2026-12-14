-- | `Variant → Variant` (+ → +) row profunctors. Three structures meet
-- | at this shape, each built on the one before:
-- |
-- |   * **`Category`** — `identity`, the wire passing every occurrence,
-- |     and `>>>`. A superclass of the merge.
-- |   * **The merge**, `VariantToVariant`: two handlers side by side, each
-- |     owning its cases of the input, both answering in one shared output
-- |     row — the copairing `[f, g]` of the coproduct, written as a
-- |     `VariantToVariant.do` block (`bind`/`discard`).
-- |   * **The strength** (`Choice`'s `left`): a handler acting on some
-- |     cases, every other case passed by. Here it is the merge with `identity` as its
-- |     residual operand, the wire owning every case `f` does not:
-- |     `variantToVariant f identity ≈ left f` under the codiagonal (both
-- |     sides leave as the one row), and with no other case `≈ f`:
-- |     `identity` is the merge's unit, named at the empty input
-- |     `variantToVariantUnit` (and at one case,
-- |     `variantToVariantResidual`).
-- |
-- | The strength at row granularity needs no word of its own, as at
-- | `×→×`: it is the merge written with the wire, `variantToVariant block
-- | identity`, the block handed its cases and every other case released
-- | unchanged (a case in both is a compile error), under `PUI.acknowledged`
-- | and `PUI.continued` over a modal or a block of modals. The strength
-- | at one label is `focusCase`, the case prism at a carrier
-- | of the merge rather than of `Choice`, which `PUI` does not
-- | instantiate. It is the dialog's lift, as `focusField` is the editor's,
-- | and at the closed singleton `focusCase @l ≈ toCase @l <<< atCase @l`.
-- | The class, the merge and the words are stated in
-- | `Data.Profunctor.Row`; this module is the shape's reading and its
-- | block form, `VariantToVariant.do`. The co-strength `Cochoice` holds
-- | raw here and needs no row form.
-- |
-- | ## Laws at `+→+`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p [ | i ] [ | o ]` is a **handler** of occurrences;
-- | the merge is `m = variantToVariant w1 w2`, inputs owned
-- | (`OwnedVariantInputs`: exactly one handler per case), outputs **one
-- | row** every operand is typed at — the **copairing** `[f, g] : A + B ->
-- | C` of the coproduct, as at `+→×`; the shared row is an equality
-- | (`SharedVariantOutputs`), as the `×→×` merge's inputs are.
-- |
-- |   1–2. **Repetition, Answer** — not owed. A variant input is
-- |      dispatched to one owner and `≈` counts every occurrence: a
-- |      handler may forward once (`identity`), respond later (`action`)
-- |      or never answer, and nothing coalesces two occurrences — no
-- |      `Eq` is ever needed. Emitting inside a feed
-- |      here is a response to an occurrence, not the echo law 2 forbids
-- |      at `×→+`.
-- |   3. **Symmetry and associativity** — up to `≈`.
-- |   4. **Projection** — `π_k` is the operand's own cases: an occurrence
-- |      of case `l` reaches the one handler owning `l` and no other
-- |      (`DisjointLabels` makes a duplicated case a compile error naming
-- |      it), and nothing else reaches a handler. `exact` is the identity:
-- |      a variant carries its one tag, so two handlers may emit the same
-- |      case, forwarded unmarked.
-- |   5. **Preservation** — vacuous: nothing is owed at a variant input.
-- |   6. **Monotonicity** — `w1 ⊑ w1'` implies
-- |      `variantToVariant w1 w2 ⊑ variantToVariant w1' w2`.
-- |
-- | On `PUI`: dispatch in, passage out — no broadcast, no gate, no state
-- | (`Applicative m` suffices; the one merge with neither feed
-- | obligation). `Cochoice`'s retraction holds raw here — `unleft (left
-- | g) = g` — the one shape where it does, which is why a knot at this
-- | shape would need no class of its own. Probes carry law and shape in
-- | test/Main.purs; 3, 4 and 6 run over every script to a bound in
-- | test/Exhaustive.purs.
-- |
-- | The shape keeps no pure leaf: a pure handling of an occurrence is
-- | applied where the occurrence is consumed, on the handler, and a
-- | closed-singleton case wrap is `w # atCase @l # toCase @l'`. Its leaves
-- | are the handlers — the `action`s, which answer when their `Aff` does,
-- | at once where it is `pure` — and the dialogs, which wait
-- | for the user — `confirmed @l`, the strength at its case (`focusCase`) over
-- | a modal whose content is a stage over the payload, confirm re-emitting
-- | the case with the content's row and cancel consuming it; and a modal,
-- | or a block of them, under `acknowledged` or `continued`, the merge
-- | beside the wire, the cases ending there or going on as the exit
-- | names. Either way a dialog among events names only its own cases, and
-- | the handler block stays typed at exactly the model-changing ones. A
-- | block of handlers is the merge as it is, written `Transaction.do`.
module Data.Profunctor.Row.VariantToVariant
  ( bind
  , discard
  )
  where

import Data.Profunctor.Row (class OwnedVariantInputs, class SharedVariantOutputs, class VariantToVariant, variantToVariant)
import Data.Unit (Unit, unit)

bind
  :: forall p i1 i2 i o1 o2 o i1l i2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => SharedVariantOutputs o1 o2 o
  => p [ | i1 ] [ | o1 ]
  -> (p [ | i1 ] [ | o1 ] -> p [ | i2 ] [ | o2 ])
  -> p [ | i ] [ | o ]
bind first cont = variantToVariant first (cont first)

discard
  :: forall p i1 i2 i o1 o2 o i1l i2l
   . VariantToVariant p
  => OwnedVariantInputs i1 i2 i i1l i2l
  => SharedVariantOutputs o1 o2 o
  => p [ | i1 ] [ | o1 ]
  -> (Unit -> p [ | i2 ] [ | o2 ])
  -> p [ | i ] [ | o ]
discard first cont = bind first (\_ -> cont unit)
