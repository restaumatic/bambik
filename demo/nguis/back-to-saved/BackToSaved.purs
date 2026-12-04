module BackToSaved (Booking, fetchBooking, oneFewer, oneMore, partyLine, saveBooking, savedLine) where

import Prelude (Unit, bind, discard, max, pure, show, (+), (-), (<>), (==))

import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)

type Booking = { saved :: Int, size :: Int }

fetchBooking :: {} -> Aff [ "Booking fetched" :: Booking ]
fetchBooking _ = do
  delay (Milliseconds 300.0)
  saved <- liftEffect savedSize
  pure (."Booking fetched" { saved, size: saved })

saveBooking :: Booking -> Aff [ "Booking saved" :: Booking ]
saveBooking booking = do
  delay (Milliseconds 300.0)
  liftEffect (saveSize booking.size)
  pure (."Booking saved" (booking { saved = booking.size }))

oneMore :: Booking -> Booking
oneMore booking = booking { size = booking.size + 1 }

oneFewer :: Booking -> Booking
oneFewer booking = booking { size = max 1 (booking.size - 1) }

partyLine :: Booking -> String
partyLine { size } = "A table for " <> show size

savedLine :: Booking -> String
savedLine { saved, size } =
  if saved == size then "Saved." else "Not saved: the server still has a table for " <> show saved <> "."

foreign import savedSize :: Effect Int

foreign import saveSize :: Int -> Effect Unit
