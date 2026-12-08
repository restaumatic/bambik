-- | The stand-in server of Back to Saved: the one booking it keeps, as a
-- | real server would between requests. Its module-level state is the
-- | fake.
module BackToSaved.Service (fetchSize, saveSize) where

import Prelude (Unit, discard, ($))

import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)

fetchSize :: Aff Int
fetchSize = do
  delay (Milliseconds 300.0)
  liftEffect $ Ref.read saved

saveSize :: Int -> Aff Unit
saveSize size = do
  delay (Milliseconds 300.0)
  liftEffect $ Ref.write size saved

saved :: Ref Int
saved = unsafePerformEffect (Ref.new 2)
