module TicketDesk (Desk, DeskRow, Guest, Picked, addGuest, countDown, deskStage, emptyDesk, expiredLine, guestLine, heldLine, holdLine, holdSeats, holdStage, partyLine, partyRoom, pay, paymentLine, priceLine, releaseHold, releaseSeats, removalLine, removeGuest, startAgain, ticketsLine, warningLine) where

import Prelude (discard, map, not, pure, show, ($), (&&), (+), (-), (/=), (<=), (<>), (==), (>=))

import Data.Array (any, filter, length, null, snoc)
import Data.Foldable (sum)
import Data.String (joinWith, toLower, trim)
import Data.Variant (match)
import Data.Variant.Case (caseText)
import Effect.Aff (Aff, Milliseconds(..), delay)

-- | One of the party: who, and on which ticket.
type Guest = { id :: Int, "Name" :: String, "Ticket" :: [ "Adult" :: {}, "Child" :: {}, "Senior" :: {} ] }

-- | The fields of the desk.
type DeskRow =
  ( "Showing" :: [ "18:00" :: {}, "21:00" :: {} ]
  , guests :: Array Guest
  , issued :: Int
  , stage :: [ party :: {}, held :: {}, booked :: {} ]
  , seconds :: Int
  )

-- | What the ticket desk holds: the showing, the party, how many guests
-- | it has numbered, how far the booking is and, while seats are held,
-- | for how many more seconds.
type Desk = { | DeskRow }

-- | The desk with one of the party picked out.
type Picked = { guest :: Guest | DeskRow }

-- | The desk before anyone has asked for a seat.
emptyDesk :: Desk
emptyDesk = { "Showing": ."18:00" {}, guests: [], issued: 0, stage: .party {}, seconds: 0 }

-- | What a seat costs, and how many a booking takes.
priceLine :: Desk -> String
priceLine _ = "Adult €12, child €7, senior €9. A booking takes up to six seats."

-- | One of the party, as a line.
guestLine :: Guest -> String
guestLine guest = named guest <> ", " <> toLower (caseText guest."Ticket")

-- | What removing a guest means.
removalLine :: Picked -> String
removalLine { guest } = named guest <> " will be taken off the party."

-- | A party has room for six.
partyRoom :: Desk -> [ room :: {}, full :: {} ]
partyRoom desk = if length desk.guests >= 6 then .full {} else .room {}

-- | How far the booking is: seats cannot be held while something is
-- | wrong with the party.
deskStage :: Desk -> [ incomplete :: {}, ready :: {}, held :: {}, booked :: {} ]
deskStage desk = match
  { party: \_ -> if null (problems desk) then .ready {} else .incomplete {}
  , held: \_ -> .held {}
  , booked: \_ -> .booked {}
  } desk.stage

-- | The booking as it stands, and what still stands in its way.
partyLine :: Desk -> String
partyLine desk = match
  { incomplete: \_ -> joinWith " " (problems desk)
  , ready: \_ -> seats desk <> ". The seats are not held yet."
  , held: \_ -> seats desk <> ". The seats are held, and not paid for."
  , booked: \_ -> "Booked and paid: " <> seats desk <> "."
  } (deskStage desk)

-- | What the party should know and may still go ahead with.
warningLine :: Desk -> String
warningLine desk = joinWith " " $
  (if any child desk.guests && late then [ "Note: the 21:00 showing ends after 23:00, which is late for a child." ] else [])
    <> (if any senior desk.guests then [ "Note: senior tickets are checked against an ID at the door." ] else [])
  where
  late = match { "18:00": \_ -> false, "21:00": \_ -> true } desk."Showing"

-- | How long held seats stay held.
holdLine :: Desk -> String
holdLine desk = match
  { held: \_ -> "The hold runs out in about " <> show desk.seconds <> " seconds."
  , party: \_ -> ""
  , booked: \_ -> ""
  } desk.stage

-- | What the party agrees to by paying.
paymentLine :: Desk -> String
paymentLine desk = "€" <> show (total desk) <> " will be charged for " <> seats desk <> ". Tickets are not refunded."

-- | The seats as just held, and for how long.
heldLine :: Desk -> String
heldLine desk = "Held: " <> seats desk <> ". The hold lasts " <> show desk.seconds <> " seconds, and nothing is paid yet."

-- | What running out of time took back.
expiredLine :: Desk -> String
expiredLine desk = "The hold ran out before payment: " <> seats desk <> " went back, and nothing was charged."

-- | The tickets as issued.
ticketsLine :: Desk -> String
ticketsLine desk = "Tickets issued for " <> joinWith ", " (map named desk.guests)

-- | One more guest, on an adult ticket until told otherwise.
addGuest :: Desk -> Aff [ "Party changed" :: Desk ]
addGuest desk = pure $ ."Party changed" $ desk
  { guests = snoc desk.guests { id: desk.issued + 1, "Name": "", "Ticket": ."Adult" {} }
  , issued = desk.issued + 1
  }

-- | The party without the guest picked.
removeGuest :: Picked -> Aff [ "Party changed" :: Desk ]
removeGuest picked = pure $ ."Party changed" $
  { "Showing": picked."Showing"
  , guests: filter (\guest -> guest.id /= picked.guest.id) picked.guests
  , issued: picked.issued
  , stage: picked.stage
  , seconds: picked.seconds
  }

-- | The desk holds the party's seats for ninety seconds.
holdSeats :: Desk -> Aff [ "Seats held" :: Desk ]
holdSeats desk = do
  delay (Milliseconds 400.0)
  pure $ ."Seats held" $ desk { stage = .held {}, seconds = 90 }

-- | How far a hold is: running while more than ten seconds are left,
-- | ending in its last ten.
holdStage :: Desk -> [ none :: {}, running :: {}, ending :: {} ]
holdStage desk = match
  { party: \_ -> .none {}
  , held: \_ -> if desk.seconds <= 10 then .ending {} else .running {}
  , booked: \_ -> .none {}
  } desk.stage

-- | Ten seconds less of the hold.
countDown :: Desk -> Aff [ "Desk changed" :: Desk ]
countDown desk = pure $ ."Desk changed" $ desk { seconds = desk.seconds - 10 }

-- | The hold has run out: the seats go back.
releaseHold :: Desk -> Aff [ "Hold expired" :: Desk ]
releaseHold desk = pure $ ."Hold expired" $ desk { stage = .party {}, seconds = 0 }

-- | The card is charged and the tickets are issued.
pay :: Desk -> Aff [ "Tickets booked" :: Desk ]
pay desk = do
  delay (Milliseconds 800.0)
  pure $ ."Tickets booked" $ desk { stage = .booked {}, seconds = 0 }

-- | The seats go back, and the party can be changed.
releaseSeats :: Desk -> Aff [ "Desk changed" :: Desk ]
releaseSeats desk = pure $ ."Desk changed" $ desk { stage = .party {}, seconds = 0 }

-- | The next booking starts with nobody in it.
startAgain :: Desk -> Aff [ "Desk changed" :: Desk ]
startAgain _ = pure $ ."Desk changed" emptyDesk

problems :: Desk -> Array String
problems desk =
  (if null desk.guests then [ "Add at least one guest." ] else [])
    <> (if any (\guest -> trim guest."Name" == "") desk.guests then [ "Every guest needs a name." ] else [])
    <> (if any child desk.guests && not (any (\guest -> not (child guest)) desk.guests) then [ "A child needs an adult or a senior in the party." ] else [])

seats :: Desk -> String
seats desk = show (length desk.guests) <> (if length desk.guests == 1 then " seat" else " seats") <> " at " <> caseText desk."Showing" <> ", €" <> show (total desk)

total :: Desk -> Int
total desk = sum (map (\guest -> match { "Adult": \_ -> 12, "Child": \_ -> 7, "Senior": \_ -> 9 } guest."Ticket") desk.guests)

named :: Guest -> String
named guest = if trim guest."Name" == "" then "A guest without a name" else trim guest."Name"

child :: Guest -> Boolean
child guest = match { "Adult": \_ -> false, "Child": \_ -> true, "Senior": \_ -> false } guest."Ticket"

senior :: Guest -> Boolean
senior guest = match { "Adult": \_ -> false, "Child": \_ -> false, "Senior": \_ -> true } guest."Ticket"
