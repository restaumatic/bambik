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
-- |     sides leave as the one row), and with no other case `≈ f`.
-- |
-- | The two words this module adds are that strength written over the
-- | merge: at row granularity `onCases`, the mirror of
-- | `RecordToRecord.onFields` (`PUI.acknowledged` and `PUI.continued` are
-- | it over a modal or a block of modals), and at one label `focusCase`,
-- | the case prism (`Data.Lens.Variant._case` at a carrier of the merge
-- | rather than of `Choice`, which `PUI` does not instantiate): the
-- | dialog's lift, as `focusField` is the editor's. The rest of the shape
-- | lives where it is not this shape's to coin: the co-strength
-- | `Cochoice` holds raw here and needs no row form; the one-sided halves
-- | `atCase`/`toCase` are on the floor (`Data.Profunctor.Row`), where
-- | `focusCase @l ≈ toCase @l <<< atCase @l` at the closed singleton.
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
-- | applied where the occurrence is consumed, on the fold, and a
-- | closed-singleton case wrap is `w # atCase @l # toCase @l'`. Its leaves
-- | are the ones that **wait**: the `action`s, and the dialogs, which wait
-- | for the user — `confirmed @l`, the strength at its case (`focusCase`) over
-- | a modal whose content is a stage over the payload, confirm re-emitting
-- | the case with the content's row and cancel consuming it; and a modal,
-- | or a block of them, under `acknowledged` or `continued`, the merge
-- | beside the wire (`onCases`), the cases ending there or going on as
-- | the exit names. Either way a dialog among events names only its own
-- | cases, and the fold block stays typed at exactly the model-changing
-- | ones.
module Data.Profunctor.Row.VariantToVariant
  ( class VariantToVariant
  , variantToVariant
  , bind
  , discard
  , focusCase
  , onCases
  )
  where
import Control.Category (class Category, identity)
import Data.Profunctor (class Profunctor, lcmap, rmap)
import Data.Profunctor.Row (class OwnedVariantInputs, class SharedVariantOutputs, atCase, toCase)
import Data.Symbol (class IsSymbol)
import Data.Function (($))
import Data.Unit (Unit, unit)
import Data.Variant (Variant, inj, on)
import Prim.Row (class Cons)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

class (Profunctor p, Category p) <= VariantToVariant p where
  variantToVariant
    :: forall i1 i2 i o1 o2 o i1l i2l
     . OwnedVariantInputs i1 i2 i i1l i2l
    => SharedVariantOutputs o1 o2 o
    => p [ | i1 ] [ | o1 ]
    -> p [ | i2 ] [ | o2 ]
    -> p [ | i ] [ | o ]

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

-- | The strength at row granularity: the cases a **block** handles taken
-- | off the row, every other case passing — the row **less the block's
-- | cases** leaves, the block merged with the wire. A case in both is a
-- | compile error. Law: `onCases f` hands a case of the block's to `f` and
-- | releases any other unchanged.
onCases
  :: forall p d r v dl rl
   . VariantToVariant p
  => OwnedVariantInputs d r v dl rl
  => p [ | d ] [ | r ]
  -> p [ | v ] [ | r ]
onCases block = variantToVariant block identity

-- | The strength at one case: a handler of case `l`'s payload lifted to
-- | the whole row, every other case passed by — the merge of the
-- | handler, owning `l` and answering as `l`, with the wire owning every
-- | other case. Law: at the closed singleton `focusCase @l ≈ toCase @l
-- | <<< atCase @l`.
focusCase
  :: forall @l p a a' b v v'
   . VariantToVariant p
  => IsSymbol l
  => Cons l a b v
  => Cons l a' b v'
  => p a a'
  -> p [ | v ] [ | v' ]
focusCase w = lcmap (on (Proxy @l) (inj (Proxy @"focus")) (inj (Proxy @"rest"))) $ variantToVariant
  (atCase @"focus" (toCase @l w))
  (atCase @"rest" (rmap background identity))
  where
  -- a passed case is one of `v'`'s other than `l`, which `Cons l a' b v'`
  -- states; `expand` would need a `Union` the two `Cons` imply
  background :: Variant b -> Variant v'
  background = unsafeCoerce
