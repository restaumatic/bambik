-- | The two legs of a component with the answers dropped, for a probe that
-- | only observes what is fed and what is emitted: `toUser` and `fromUser`
-- | at `Unit`. The library has no such form: a component is registered,
-- | and each leg passes the answer back.
module Test.Observing (Handles, fromHandles, handles) where

import Prelude

import Data.Either (Either(..), either)
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref as Ref
import PUI (PUI(..))

type Handles i o =
  { toUser :: i -> Effect Unit
  , fromUser :: (o -> Effect Unit) -> Effect Unit
  }

fromHandles :: forall m i o. Functor m => m (Handles i o) -> PUI m i o
fromHandles = PUI <<< map \h prop -> h.fromUser (void <<< prop) $> \i -> h.toUser i $> pure unit

-- The component registers on whichever leg is used first, its
-- continuation read through a ref, so a probe may feed before it listens.
handles :: forall m i o. MonadEffect m => PUI m i o -> m (Handles i o)
handles (PUI built) = do
  reg <- built
  propRef <- liftEffect $ Ref.new Nothing
  legRef <- liftEffect $ Ref.new Nothing
  let
    registered = do
      Ref.write (Just (Left [])) legRef
      leg <- reg \o -> (Ref.read propRef >>= traverse_ (_ $ o)) $> pure unit
      held <- Ref.read legRef
      Ref.write (Just (Right leg)) legRef
      for_ held (either (traverse_ (void <<< leg)) (const (pure unit)))
    fed i = Ref.read legRef >>= case _ of
      Nothing -> registered *> fed i
      Just (Left held) -> Ref.write (Just (Left (held <> [ i ]))) legRef
      Just (Right leg) -> void $ leg i
  pure
    { toUser: fed
    , fromUser: \prop -> do
        Ref.write (Just prop) propRef
        Ref.read legRef >>= case _ of
          Nothing -> registered
          _ -> pure unit
    }
