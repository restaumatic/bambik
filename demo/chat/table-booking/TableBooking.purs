module TableBooking (Booking, Conversation, Reception, Remark, Speaker, bookTable, bookingLine, bookingStage, confirmationLine, guestSpoke, quietEvening, remarkLine, startAnother, youSpoke) where

import Prelude (discard, otherwise, pure, ($), (+), (<>), (==))

import Data.Array (last, snoc, takeEnd)
import Data.Maybe (maybe)
import Data.String (toLower, trim)
import Data.Variant (match)
import Data.Variant.Case (caseText)
import Effect.Aff (Aff, Milliseconds(..), delay)

-- | What the restaurant's reception holds: the conversation with a guest,
-- | and the table being booked.
type Reception = { "Conversation" :: Conversation, "Booking" :: Booking }

-- | The reception before the first guest: nothing said, the usual table.
quietEvening :: Reception
quietEvening = { "Conversation": silence, "Booking": blankBooking }

-- | A table being booked: who for, how many, when and where, and whether
-- | the restaurant has taken the booking.
type Booking =
  { "Name" :: String
  , "Guests" :: [ "Two" :: {}, "Four" :: {}, "Six" :: {} ]
  , "Time" :: [ "18:00" :: {}, "19:30" :: {}, "21:00" :: {} ]
  , "By the window" :: Boolean
  , progress :: [ open :: {}, booked :: {} ]
  }

-- | A booking nobody has filled in: the evening's usual table.
blankBooking :: Booking
blankBooking = { "Name": "", "Guests": ."Two" {}, "Time": ."19:30" {}, "By the window": false, progress: .open {} }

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
table booking = "A table for " <> toLower (caseText booking."Guests") <> " at " <> caseText booking."Time" <> place
  where
  place
    | booking."By the window" = ", by the window"
    | otherwise = ""

-- | Who said a remark: the guest, or the assistant, "You" to whoever reads the conversation.
type Speaker = [ "Guest" :: {}, "You" :: {} ]

-- | Something said, and its place in the conversation.
type Remark = { nth :: Int, speaker :: Speaker, words :: String }

-- | The conversation: what each party said last, and the remarks kept.
type Conversation = { "Guest" :: String, "You" :: String, remarks :: Array Remark }

-- | A conversation before anybody has spoken.
silence :: Conversation
silence = { "Guest": "", "You": "", remarks: [] }

-- | A remark as the conversation tells it.
remarkLine :: Remark -> String
remarkLine { speaker, words } = caseText speaker <> ": " <> words

-- | The guest's words join the conversation.
guestSpoke :: Conversation -> Aff [ "Remark noted" :: Conversation ]
guestSpoke talk = pure $ ."Remark noted" $ noted (."Guest" {}) talk."Guest" talk

-- | The assistant's words join the conversation.
youSpoke :: Conversation -> Aff [ "Remark noted" :: Conversation ]
youSpoke talk = pure $ ."Remark noted" $ noted (."You" {}) talk."You" talk

-- The conversation keeps its last twelve remarks: what was said before
-- them is no longer told.
noted :: Speaker -> String -> Conversation -> Conversation
noted speaker words talk = talk { remarks = takeEnd 12 $ snoc talk.remarks { nth: maybe 1 (\remark -> remark.nth + 1) (last talk.remarks), speaker, words } }
