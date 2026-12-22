module TableBooking (Booking, blankBooking, bookTable, bookedLine, bookingLine, bookingStage, confirmationLine, startAnother) where

import Prelude (discard, otherwise, pure, ($), (<>), (==))

import Data.String (toLower, trim)
import Data.Variant (match)
import Data.Variant.Case (caseText)
import Effect.Aff (Aff, Milliseconds(..), delay)

-- | A table being booked: who for, how many, when and where, and whether
-- | the restaurant has taken the booking.
type Booking =
  { "Name" :: String
  , "Table" ::
      { "Guests" :: [ "2" :: {}, "4" :: {}, "6" :: {} ]
      , "Time" :: [ "18:00" :: {}, "19:30" :: {}, "21:00" :: {} ]
      , "By the window" :: Boolean
      }
  , progress :: [ open :: {}, booked :: {} ]
  }

-- | A booking nobody has filled in: the evening's usual table.
blankBooking :: Booking
blankBooking = { "Name": "", "Table": { "Guests": ."2" {}, "Time": ."19:30" {}, "By the window": false }, progress: .open {} }

-- | How far a booking is: a table cannot be booked without a name, and a
-- | booked one is no longer changed.
bookingStage :: Booking -> [ unnamed :: {}, ready :: {}, booked :: {} ]
bookingStage booking = match
  { booked: \_ -> .booked {}
  , open: \_ -> if trim booking."Name" == "" then .unnamed {} else .ready {}
  } booking.progress

-- | The booking as it stands.
bookingLine :: Booking -> String
bookingLine booking = match
  { unnamed: \_ -> table booking <> ". It needs a name before it can be booked."
  , ready: \_ -> table booking <> ", for " <> trim booking."Name" <> ". Not booked yet."
  , booked: \_ -> "Booked: " <> toLower (table booking) <> ", for " <> trim booking."Name" <> "."
  } (bookingStage booking)

-- | What the guest agrees to when the table is booked.
confirmationLine :: Booking -> String
confirmationLine booking = table booking <> " will be held for " <> trim booking."Name" <> " for fifteen minutes."

-- | What the restaurant has taken.
bookedLine :: Booking -> String
bookedLine booking = "The restaurant has taken the booking: " <> toLower (table booking) <> ", for " <> trim booking."Name" <> ", held for fifteen minutes."

type Done = [ "Table booked" :: Booking, "Booking cleared" :: Booking ]

-- | The restaurant takes the booking.
bookTable :: Booking -> Aff Done
bookTable booking = do
  delay (Milliseconds 600.0)
  pure $ ."Table booked" $ booking { progress = .booked {} }

-- | A new booking starts from the usual table.
startAnother :: Booking -> Aff Done
startAnother _ = pure $ ."Booking cleared" blankBooking

table :: Booking -> String
table { "Table": asked } = "A table for " <> caseText asked."Guests" <> " at " <> caseText asked."Time" <> place
  where
  place
    | asked."By the window" = ", by the window"
    | otherwise = ""
