-- | The two legs of a component with the answers dropped, for a probe that
-- | only observes what is fed and what is emitted: `toUser` and `fromUser`
-- | at `Unit`. The library has no such form — a leaf or a container passes
-- | the answer back (`PUI.Legs`).
module Test.Observing (Handles, fromHandles, handles) where

import Prelude

import Effect (Effect)
import Effect.Class (class MonadEffect)
import PUI (PUI, fromLegs, legs)

type Handles i o =
  { toUser :: i -> Effect Unit
  , fromUser :: (o -> Effect Unit) -> Effect Unit
  }

fromHandles :: forall m i o. Functor m => m (Handles i o) -> PUI m i o
fromHandles = fromLegs <<< map \h ->
  { toUser: \i -> h.toUser i $> pure unit
  , fromUser: \prop -> h.fromUser (void <<< prop)
  }

handles :: forall m i o. MonadEffect m => PUI m i o -> m (Handles i o)
handles w = legs w <#> \l ->
  { toUser: void <<< l.toUser
  , fromUser: \prop -> l.fromUser \o -> prop o $> pure unit
  }
