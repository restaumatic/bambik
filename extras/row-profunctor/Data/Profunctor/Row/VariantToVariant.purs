-- | `Variant → Variant` (+ → +) row profunctors:
-- |
-- |   * **strength** — `Choice` (ecosystem, with a `(->)` instance): the
-- |     case prism. Its co-strength `Cochoice` is the ecosystem's too,
-- |     their optics `Data.Lens.Prism` and `Data.Lens.Coprism`; none
-- |     mentions a row, so none lives here, and the focus/background
-- |     dispatch `splitVariant` sits on the floor.
-- |   * **shape class** — `VariantToVariant`, the binary **merge**, with
-- |     its qualified-do sugar (`bind`/`discard`).
-- |   * **free functions** — over the strength: `focusCase` (one case, the
-- |     value-level prism, the background passing — the lift every
-- |     vocabulary dialog is built with, as every editor is `focusField
-- |     @l`-lifted), `onCase` (one case handed to a handler that
-- |     answers nothing on it, the background passing: the row less that
-- |     case) and `onCases` (the cases a block handles, the others
-- |     passing: the merge under the codiagonal, the mirror of
-- |     `RecordToRecord.onFields`). The one-sided halves `atCase`/`toCase` live on the floor,
-- |     and take only their case, since there the case is the caller's to
-- |     name (a status is its face over its label, adopted as its case:
-- |     `snackbar f = snackbarFace (reflectSymbol (Proxy @l)) # atCase @l
-- |     # folding @l f`). No co-strength row form: an app's loop is cut
-- |     at its record junction (`Data.Profunctor.Row`, *What is
-- |     deliberately not here*).
-- |
-- | Laws of the single-label words: `atCase @l >>> toCase @l` is
-- | `identity` at the closed singleton, and there the focus is its two
-- | halves, `focusCase @l = toCase @l <<< atCase @l` (test/Main.purs). The
-- | derivation runs that way only: a two-sided wrap cannot be split into
-- | one side's, so the two halves are generators, not `focusCase`
-- | specialised. There is no rename (`Data.Profunctor.Row`, the
-- | single-label grid).
-- |
-- | ## Laws at `+→+`
-- |
-- | The six laws of Data.Profunctor.Row ("The laws") read at this shape:
-- | a component `w :: p [ | i ] [ | o ]` is a **handler** of occurrences;
-- | the merge is `m = variantToVariant w1 w2`, inputs owned
-- | (`OwnedVariantInputs`: exactly one handler per case), outputs **one
-- | row** every operand is typed at — the **copairing** `[f, g] : A + B ->
-- | C` of the coproduct, as at `+→×`; the shared row is an equality (`SharedVariantOutputs`), as
-- | the `×→×` merge's inputs are (an inclusive union until 2026-10-07).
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
-- | `focusField`'s `+ → +` transpose — the closed-singleton case wrap
-- | `p f f' -> p [ l :: f ] [ l' :: f' ]` — is **deliberately absent**: it
-- | is already `lcmap`/`rmap` around `w # atCase @l # toCase @l'`, and a
-- | pure handling of an occurrence is applied where the occurrence is
-- | consumed, on the fold (admitted briefly as `handler @l f` and deleted,
-- | 2026-10-03), so the `+→+` shape keeps no pure leaf. Its leaves are
-- | the ones that **wait**: the `action`s, and the dialogs, which wait for
-- | the user — `confirmed @l` (`focusCase @l` over a modal whose content
-- | is a stage over the payload: confirm re-emits the case with the
-- | content's row, cancel consumes it) and `modal @l` under
-- | `acknowledged` (`onCase @l` over the leaf it follows, its release
-- | dropped: the case consumed, the row less it leaving). These are the
-- | two words that pass background cases through a `+→+` stage, each
-- | over its strength form and never over the merge, so a dialog among
-- | events names only its own case and the fold block stays typed at
-- | exactly the model-changing cases (until 2026-10-17 `confirmed` was a
-- | `+→×` leaf folding on confirm).
module Data.Profunctor.Row.VariantToVariant
  ( class VariantToVariant
  , variantToVariant
  , bind
  , discard
  , focusCase
  , onCase
  , onCases
  )
  where
import Data.Either (Either(..), either)
import Control.Category (identity)
import Control.Semigroupoid ((<<<))
import Data.Lens.Prism (prism)
import Data.Maybe (maybe)
import Data.Profunctor (class Profunctor, dimap)
import Data.Profunctor.Choice (class Choice, left)
import Data.Profunctor.Row (class OwnedVariantInputs, class SharedVariantOutputs)
import Data.Symbol (class IsSymbol)
import Data.Unit (Unit, unit)
import Data.Variant (class Contractable, Variant, contract, inj, on)
import Prim.Row (class Cons, class Union)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

class Profunctor p <= VariantToVariant p where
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

-- | The case prism: the payload of case `l` handed to the leaf, whose
-- | emissions leave as case `l` again, every other case passing through
-- | untouched — `focusField`'s `+→+` transpose, constrained like it by
-- | the two `Cons` alone (the background `b` is what both rows share).
-- | At `f = f'` it is the dialog lift: a modal whose content is a stage
-- | over the payload is `focusCase @l`-lifted into the event row
-- | (`confirmed @l`, every vocabulary with a dialog), as an editor is `focusField @l`-lifted
-- | into the model row. Laws: `focusCase @l identity ≈ identity`; a leaf
-- | that answers no feed (a cancelled dialog) is a `⊑`-refinement of it.
focusCase
  :: forall @l p f f' b v v1
   . IsSymbol l
  => Cons l f b v
  => Cons l f' b v1
  => Choice p
  => p f f'
  -> p [ | v ] [ | v1 ]
focusCase =
  prism
    (inj (Proxy @l))
    (on (Proxy @l) Right (Left <<< background))
  where
  -- a background value is one of `v1`'s cases other than `l`, which
  -- `Cons l f' b v1` states; `expand` would say the same under a
  -- `Union b _ v1` the two `Cons` already imply
  background :: Variant b -> Variant v1
  background = unsafeCoerce

-- | Case `l` handed to a handler, every other case passing through: the
-- | row **less `l`** leaves, so what the handler does not re-emit is
-- | consumed — the `+→+` stage that eliminates a case. The handler's
-- | output is the background row, where a status face, releasing nothing,
-- | is typed at any row (`PUI.acknowledged` after a vocabulary's `modal @l`: a modal that
-- | dismisses, the event dying with its copy read). `focusCase @l` keeps
-- | the case in the row; `onCase @l` is for the stage that may not re-emit
-- | it, so the fold block after it is typed at exactly what folds.
-- | Law: `onCase @l identity ≈ identity` at `b = v`'s background, and the
-- | silent handler's `onCase` is `⊑` the wire.
onCase
  :: forall @l p a b v
   . IsSymbol l
  => Cons l a b v
  => Choice p
  => p a [ | b ]
  -> p [ | v ] [ | b ]
onCase = prism identity (on (Proxy @l) Right Left)

-- | The cases a **block** handles, every other case passing through: the
-- | row **less the block's cases** leaves. The block is a `+→+` stage
-- | over the cases it owns, typed `[ | d ] → [ | r ]`, answering in the
-- | row of the cases it does not own; this is the copairing **under the
-- | codiagonal**, `Choice`'s `left` with the other cases as the
-- | background, both sides leaving as the one row — the mirror of
-- | `RecordToRecord.onFields`, the pairing under the diagonal. `onCase
-- | @l` is it over one handler fed the bare payload rather than a
-- | one-case variant, and at `PUI` it is the merge beside the wire,
-- | `variantToVariant block identity`, which needs the carrier's merge
-- | where this needs only the strength. A label in both `d` and `r` is
-- | the block's, as `Record.union` is left-biased in `onFields`. Laws: at
-- | `(->)`, `onCases f` is `f` on a case of the block's and `identity`
-- | on any other; `onCases (atCase @l h) = onCase @l h`.
onCases
  :: forall p d r v
   . Union d r v
  => Contractable v d
  => Choice p
  => p [ | d ] [ | r ]
  -> p [ | v ] [ | r ]
onCases block = dimap split (either identity identity) (left block)
  where
  -- a case not among `d`'s is one of `r`'s, which `Union d r v` states
  split :: [ | v ] -> Either [ | d ] [ | r ]
  split v = maybe (Right (unsafeCoerce v)) Left (contract v)
