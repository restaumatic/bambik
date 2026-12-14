module BackToSaved (Booking, fetchBooking, oneFewer, oneMore, partyLine, saveBooking, savedLine) where

import Prelude (bind, discard, max, pure, show, ($), (+), (-), (<>), (==))

import BackToSaved.Service (fetchSize, saveSize)
import Effect.Aff (Aff)

type Booking = { saved :: Int, size :: Int }

fetchBooking :: {} -> Aff [ "Booking fetched" :: Booking ]
fetchBooking _ = do
  saved <- fetchSize
  pure (."Booking fetched" { saved, size: saved })

type Done = [ "Party resized" :: Booking, "Booking saved" :: Booking ]

saveBooking :: Booking -> Aff Done
saveBooking booking = do
  saveSize booking.size
  pure (."Booking saved" (booking { saved = booking.size }))

oneMore :: Booking -> Aff Done
oneMore booking = pure $ ."Party resized" $ booking { size = booking.size + 1 }

oneFewer :: Booking -> Aff Done
oneFewer booking = pure $ ."Party resized" $ booking { size = max 1 (booking.size - 1) }

partyLine :: Booking -> String
partyLine { size } = "A table for " <> show size

savedLine :: Booking -> String
savedLine { saved, size } =
  if saved == size then "Saved." else "Not saved: the server still has a table for " <> show saved <> "."
