-- | The **`Shutter`** — the profunctor-encoded optic of
-- | `Data.Profunctor.Resolving`'s `resolve`, for the coined `× → +` shape.
-- | Both the class and the optic are this library's. Its co-optic is
-- | `Data.Lens.Coshutter`, and nothing here mentions a row; it has no row
-- | form (`Data.Profunctor.Row`, *What is deliberately not here*).
-- |
-- | **Soundness, not completeness.** `shutterE` constructs an inhabitant
-- | from any existential datum — sound. The converse (every inhabitant of
-- | the ∀-type arises from one existential) is **deliberately not claimed**:
-- | Pastro–Street needs the action's unit and composition coherences, which
-- | the mixed strength provably lacks (`Data.Profunctor.Resolving`) — and
-- | the gap is real: `identity` inhabits `Shutter a b a b`, while every
-- | existential shutter carries an escape `s → t` (the collapsed form
-- | below), which `identity` has none of. The ∀-type also holds bare
-- | `dimap`s and multi-application chains no single `shutterE` produces.
-- | The library only ever uses the sound direction.
-- |
-- | An optic over a strength, mentioning no `PUI`, row or carrier — hence
-- | the `Data.Lens.*` name and the `extras/lenses` root; unlike
-- | `Colens`/`Coprism` it could not be upstreamed alone, since its class is
-- | coined too. Law-tested, reached by no demo.
module Data.Lens.Shutter
  ( Shutter
  , shutter
  , shutterE
  )
  where

import Data.Either (Either, either)
import Data.Profunctor (dimap)
import Data.Profunctor.Resolving (class Resolving, resolve)
import Data.Tuple (Tuple(..))

-- | The optic `resolve` encodes: the **Shutter**. Eliminating the residual `c`
-- | (instantiated to `s`) by co-Yoneda collapses `∃c. (s → a × c) × (b + c → t)`
-- | to `(view : s → a) × (build : b → t) × (escape : s → t)` — a lens that can
-- | *snap shut*: run the focus and `build` (the `Done` branch), or `escape`
-- | straight to `t` (the `Loop`/short-circuit). Like a camera shutter: it opens,
-- | loops while held, then snaps to a single captured value.
type Shutter s t a b = forall p. Resolving p => p a b -> p s t

shutter :: forall s t a b. (s -> a) -> (b -> t) -> (s -> t) -> Shutter s t a b
shutter view build escape g = shutterE (\s -> Tuple (view s) s) (either build escape) g

-- | Construct a `Shutter` straight from its **existential encoding**
-- | `∃c. (s → a × c) × (b + c → t)`: pick the residual `c`, then supply `decon`
-- | (split `s` into a focus `a` and the residual `c`) and `recon` (rebuild `t`
-- | from the focus result `b` — the `Done` branch — *or* the residual `c` — the
-- | `Loop`/escape branch). The quantified `c` is exactly the eliminator of that
-- | existential; `resolve` is the carrier that threads `c`. `shutter` is this at
-- | the co-Yoneda witness `c := s` (`decon = \s -> Tuple (view s) s`,
-- | `recon = either build escape`).
-- |
-- | A business shutter names its residual. Submitting an order keeps the
-- | draft id aside: the order is placed, or the shutter snaps shut to the
-- | saved draft.
-- |
-- | ```purescript
-- | data OrderResult = Placed Confirmation | SavedDraft DraftId
-- |
-- | submitOrder
-- |   :: Shutter { items :: Array String, draftId :: DraftId } OrderResult (Array String) Confirmation
-- | submitOrder = shutterE (\form -> Tuple form.items form.draftId) (either Placed SavedDraft)
-- | ```
shutterE :: forall s t a b c. (s -> Tuple a c) -> (Either b c -> t) -> Shutter s t a b
shutterE decon recon g = dimap decon recon (resolve g)
