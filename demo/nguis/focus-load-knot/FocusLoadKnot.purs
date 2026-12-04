module FocusLoadKnot (Visit, visit, visitLine) where

import Prelude (bind, discard, pure, show, (<>))

import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)

type Visit = { "Note" :: String, visit :: Int }

visit :: {} -> Aff [ "Visited" :: Visit ]
visit _ = do
  delay (Milliseconds 50.0)
  n <- liftEffect nextVisit
  pure (."Visited" { "Note": "", visit: n })

visitLine :: Visit -> String
visitLine v = "Visit " <> show v.visit

foreign import nextVisit :: Effect Int
