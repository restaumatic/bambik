module TaxiLine (Ride, askAgain, blankRide, bookRide, bookedLine, confirmationLine, destinationHeardLine, endCall, pickupHeardLine, rideLine, rideStage, silenceLine, takeAgain) where

import Prelude (discard, otherwise, pure, ($), (+), (<), (<>), (==))

import Data.String (trim)
import Data.Variant (match)
import Effect.Aff (Aff, Milliseconds(..), delay)

-- | A ride being taken down on the phone: from where, to where, in
-- | which car, how far the call has come, and how often the line has
-- | asked into a silence.
type Ride =
  { "Pickup" :: String
  , "Destination" :: String
  , "Car" :: [ "Standard" :: {}, "Estate" :: {}, "Minibus" :: {} ]
  , progress :: [ taking :: {}, booked :: {}, closed :: {} ]
  , unanswered :: Int
  }

-- | A call just picked up: nothing taken down, a standard car.
blankRide :: Ride
blankRide = { "Pickup": "", "Destination": "", "Car": ."Standard" {}, progress: .taking {}, unanswered: 0 }

-- | How far the call is, one thing at a time: first where from, then
-- | where to, and only then can the ride be booked. A booked one is no
-- | longer changed, and a closed line takes nothing more.
rideStage :: Ride -> [ pickup :: {}, destination :: {}, ready :: {}, booked :: {}, closed :: {} ]
rideStage ride = match
  { booked: \_ -> .booked {}
  , closed: \_ -> .closed {}
  , taking: \_ -> stage
  } ride.progress
  where
  stage
    | trim ride."Pickup" == "" = .pickup {}
    | trim ride."Destination" == "" = .destination {}
    | otherwise = .ready {}

-- | The ride as it stands.
rideLine :: Ride -> String
rideLine ride = match
  { pickup: \_ -> "The ride needs a pickup address."
  , destination: \_ -> "The ride starts at " <> trim ride."Pickup" <> ". It needs a destination."
  , ready: \_ -> "The ride: " <> car ride <> " " <> route ride <> ", " <> fare ride <> ". Not booked yet."
  , booked: \_ -> "Booked: " <> car ride <> " " <> route ride <> ", " <> fare ride <> "."
  , closed: \_ -> "The line is closed. No ride was booked."
  } (rideStage ride)

-- | A pickup address as it was heard, for the caller to agree to.
pickupHeardLine :: Ride -> String
pickupHeardLine ride = "The pickup address was heard as: " <> trim ride."Pickup" <> "."

-- | A destination as it was heard, for the caller to agree to.
destinationHeardLine :: Ride -> String
destinationHeardLine ride = "The destination was heard as: " <> trim ride."Destination" <> "."

-- | What the caller agrees to when the ride is booked.
confirmationLine :: Ride -> String
confirmationLine ride = "The dispatcher will send " <> car ride <> " " <> route ride <> " right away, for " <> fare ride <> ", to be paid to the driver."

-- | What the dispatcher has taken.
bookedLine :: Ride -> String
bookedLine ride = "The dispatcher has sent " <> car ride <> " " <> route ride <> ". It arrives in about eight minutes; the fare is " <> fare ride <> "."

-- | What the line makes of a silence: the first two are asked into, the
-- | third has closed the line.
silenceLine :: Ride -> String
silenceLine ride = match
  { taking: \_ -> askedAgainLine ride
  , booked: \_ -> askedAgainLine ride
  , closed: \_ -> closedLine ride
  } ride.progress

askedAgainLine :: Ride -> String
askedAgainLine ride = "The caller has said nothing for twenty seconds, for the " <> (if ride.unanswered == 1 then "first" else "second") <> " time. After the third such silence the line closes."

closedLine :: Ride -> String
closedLine _ = "The caller said nothing for twenty seconds a third time, so the line has closed and nothing was booked."

-- | The dispatcher sends the car.
bookRide :: Ride -> Aff [ "Ride booked" :: Ride ]
bookRide ride = do
  delay (Milliseconds 800.0)
  pure $ ."Ride booked" $ ride { progress = .booked {} }

-- | Both addresses are taken down afresh, for a caller who has changed
-- | their mind or was misheard after all.
takeAgain :: Ride -> Aff [ "Addresses cleared" :: Ride ]
takeAgain ride = pure $ ."Addresses cleared" $ ride { "Pickup" = "", "Destination" = "" }

-- | The caller said nothing: the first two silences are asked into,
-- | the third closes the line.
askAgain :: Ride -> Aff [ "Silence answered" :: Ride ]
askAgain ride
  | ride.unanswered < 2 = pure $ ."Silence answered" $ ride { unanswered = ride.unanswered + 1 }
  | otherwise = pure $ ."Silence answered" $ ride { progress = .closed {}, unanswered = ride.unanswered + 1 }

-- | The caller hung up: a ride not booked by then is dropped, a booked
-- | one stands.
endCall :: Ride -> Aff [ "Call ended" :: Ride ]
endCall ride = pure $ ."Call ended" $ ride { progress = match { taking: \_ -> .closed {}, booked: \_ -> .booked {}, closed: \_ -> .closed {} } ride.progress }

car :: Ride -> String
car ride = match { "Standard": \_ -> "a standard car", "Estate": \_ -> "an estate car", "Minibus": \_ -> "a minibus" } ride."Car"

route :: Ride -> String
route ride = "from " <> trim ride."Pickup" <> " to " <> trim ride."Destination"

-- a flat fare by the car
fare :: Ride -> String
fare ride = match { "Standard": \_ -> "25", "Estate": \_ -> "32", "Minibus": \_ -> "48" } ride."Car" <> " zloty"
