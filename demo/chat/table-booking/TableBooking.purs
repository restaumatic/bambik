module TableBooking (Booking, askAgain, askedAgainLine, blankBooking, bookTable, bookedLine, bookingLine, bookingStage, confirmationLine, endCall, nameHeardLine, silenceStage, startAnother) where

import Prelude (discard, otherwise, pure, ($), (+), (<), (<>), (==))

import Data.String (toLower, trim)
import Data.Variant (match)
import Data.Variant.Case (caseText)
import Effect.Aff (Aff, Milliseconds(..), delay)

-- | A table being booked: who for, how many, when and where, whether
-- | the restaurant has taken the booking, and, on a call, how often the
-- | restaurant has asked into a silence.
type Booking =
  { "Name" :: String
  , "Table" ::
      { "Guests" :: [ "2" :: {}, "4" :: {}, "6" :: {} ]
      , "Time" :: [ "18:00" :: {}, "19:30" :: {}, "21:00" :: {} ]
      , "By the window" :: Boolean
      }
  , progress :: [ open :: {}, booked :: {} ]
  , unanswered :: Int
  }

-- | A booking nobody has filled in: the evening's usual table.
blankBooking :: Booking
blankBooking = { "Name": "", "Table": { "Guests": ."2" {}, "Time": ."19:30" {}, "By the window": false }, progress: .open {}, unanswered: 0 }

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

-- | A name as it was heard on a call, for the caller to agree to.
nameHeardLine :: Booking -> String
nameHeardLine booking = "The name was heard as: " <> trim booking."Name" <> "."

-- | What the restaurant makes of a silence on a call.
askedAgainLine :: Booking -> String
askedAgainLine booking = "The caller has said nothing for twenty seconds, for the " <> (if booking.unanswered == 1 then "first" else "second") <> " time."

-- | The restaurant takes the booking.
bookTable :: Booking -> Aff [ "Table booked" :: Booking ]
bookTable booking = do
  delay (Milliseconds 600.0)
  pure $ ."Table booked" $ booking { progress = .booked {} }

-- | A new booking starts from the usual table.
startAnother :: Booking -> Aff [ "Booking cleared" :: Booking ]
startAnother _ = pure $ ."Booking cleared" blankBooking

-- | Whether a silence on a call is still asked into: the first two are,
-- | while the booking is open, and after that the restaurant waits
-- | without a word.
silenceStage :: Booking -> [ asked :: {}, left :: {} ]
silenceStage booking = match
  { open: \_ -> if booking.unanswered < 2 then .asked {} else .left {}
  , booked: \_ -> .left {}
  } booking.progress

-- | The caller said nothing, and is asked again.
askAgain :: Booking -> Aff [ "Asked again" :: Booking ]
askAgain booking = pure $ ."Asked again" $ booking { unanswered = booking.unanswered + 1 }

-- | The caller hung up: a booking not taken by then is dropped, a
-- | taken one stands.
endCall :: Booking -> Aff [ "Call ended" :: Booking ]
endCall booking = pure $ ."Call ended" $ match { open: \_ -> blankBooking, booked: \_ -> booking } booking.progress

table :: Booking -> String
table { "Table": asked } = "A table for " <> caseText asked."Guests" <> " at " <> caseText asked."Time" <> place
  where
  place
    | asked."By the window" = ", by the window"
    | otherwise = ""
