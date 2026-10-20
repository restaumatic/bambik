module Registration.Desk (admit) where

import Prelude (bind, discard, pure)

import Data.Array (elem, snoc)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)
import Effect.Ref (Ref, modify_, new, read)
import Effect.Unsafe (unsafePerformEffect)

admit :: String -> Aff [ admitted :: {}, duplicate :: {} ]
admit email = do
  delay (Milliseconds 800.0)
  guests <- liftEffect (read fakeGuestList)
  if email `elem` guests then pure (.duplicate {})
  else do
    liftEffect (modify_ (\known -> snoc known email) fakeGuestList)
    pure (.admitted {})

fakeGuestList :: Ref (Array String)
fakeGuestList = unsafePerformEffect (new [])
