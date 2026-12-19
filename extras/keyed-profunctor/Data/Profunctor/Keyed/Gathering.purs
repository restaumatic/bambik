-- | The **gathering collection**: the `}[` member of the keyed square,
-- | `Resolving`'s analogue over a runtime key — the array fed whole, each
-- | element fed its own row, every element's emission leaving on the one
-- | shared channel as it happens. It shares `Acting`'s keyed, retaining
-- | reconciliation (survivors re-fed in place, entrants built, leavers
-- | removed), so an element emitting cases keeps its instance across
-- | feeds; what differs is the output side, a variant, which no gate can
-- | wait on.
-- |
-- | The key is the square's (`Data.Profunctor.Keyed`, *The key*): field
-- | `l` of the element's row. The class primitive emits each occurrence
-- | beside its element's key; the label form drops it, the output being
-- | an occurrence and not the element's row, so there is no key field to
-- | re-set.
-- |
-- | ## Laws
-- |
-- |   * **empty** — fed `[]`, nothing: there is no occurrence to fabricate.
-- |   * **singleton** — fed `[a]`, behaves as the element fed `a`.
-- |   * **passage** — each element emission is forwarded at once, untagged
-- |     and ungated; nothing is retained for the channel.
-- |   * **arming** — a feed fires nothing where no element does: the
-- |     class adds no answer of its own, and arming is the elements' own
-- |     protocol (a carrier's `}[` components arm; `PUI`'s `edits` makes a
-- |     `}{` component one by dropping its answers inside the feed). There
-- |     is no identity law: `gathering identity` would echo every survivor on
-- |     every feed, a repeated array included, which law 1 forbids at a
-- |     variant output.
-- |   * **monotonicity** — `p ⊑ p'` implies `gathering p ⊑ gathering p'`.
-- |
-- | ## Forms
-- |
-- | `gathered @l`, `gatheredOf @l proj` and `gatheredAt @l @t`, each
-- | described at its definition; the MDC2/MDC3 vocabularies' `listOf` is
-- | `gatheredOf` over picked rows.
-- |
-- | ## The carrier
-- |
-- | The instance is the carrier's: `PUI` holds a generic `Hosting m node
-- | =>` instance over the keyed reconciler it shares with `Acting`, with
-- | passage where `Acting` gates.
module Data.Profunctor.Keyed.Gathering
  ( class Gathering
  , gathering
  , gathered
  , gatheredOf
  , gatheredAt
  ) where

import Prelude

import Data.Profunctor (class Profunctor, dimap, lcmap)
import Data.Profunctor.Keyed (keyed)
import Data.Profunctor.Keyed.Structural (withStructuralOrd)
import Data.Symbol (class IsSymbol)
import Data.Tuple (Tuple, snd)
import Prim.Row (class Cons)
import Record (get) as Record
import Type.Proxy (Proxy(..))

-- | The class primitive: the keyed array in, each element's emission out
-- | beside its element's key. Carriers implement this; the vocabulary form
-- | is `gathered @l`.
class Profunctor p <= Gathering p where
  gathering :: forall k a b. Ord k => p a b -> p (Array (Tuple k a)) (Tuple k b)

-- | The gathering collection keyed by the element's identity field `l`.
gathered :: forall @l r p k b v. Gathering p => IsSymbol l => Cons l k b r => p { | r } [ | v ] -> p (Array { | r }) [ | v ]
gathered w = withStructuralOrd @k (dimap (map (keyed @l)) snd (gathering w))

-- | `gathered` over a projection of the fed value
-- | (`w # gatheredOf @"key" keyPad`).
gatheredOf :: forall @l r p k b a v. Gathering p => IsSymbol l => Cons l k b r => (a -> Array { | r }) -> p { | r } [ | v ] -> p a [ | v ]
gatheredOf f w = lcmap f (gathered @l w)

-- | `gathered` over an array the fed row holds: keyed by field `l` of each
-- | element, the array field `t` of the fed row, both named by label
-- | (`w # gatheredAt @"key" @"cells"`). An array derived from the row
-- | is a projection, `gatheredOf`.
gatheredAt :: forall @l @t p k b1 b2 r1 r v. Gathering p => IsSymbol l => IsSymbol t => Cons l k b1 r1 => Cons t (Array { | r1 }) b2 r => p { | r1 } [ | v ] -> p { | r } [ | v ]
gatheredAt = gatheredOf @l (Record.get (Proxy @t))
