module TaxiLine.Call (taxiLine) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, edits, inCase, looped, provided, providedAt, stepped, with)
import PUI.Chat (asks, asksWhich, confirmed, offers, option, reports, says, topic, working)
import PUI.Chat.Call (loses, waits)
import PUI.Chat.Claude (claudeCall)
import QualifiedDo.Semigroupoid as Semigroupoid
import TaxiLine (askAgain, blankRide, bookRide, bookedLine, confirmationLine, destinationHeardLine, endCall, pickupHeardLine, rideLine, rideStage, silenceLine, takeAgain)

taxiLine :: Effect Unit
taxiLine =
  claudeCall $ Semigroupoid.do
    topic "Taxi line"
    ( Semigroupoid.do
      asks @"Pickup" # edits @"Pickup heard"
      confirmed @"Pickup heard" $ says pickupHeardLine
      capture @"Pickup heard" ) # stepped # inCase @"pickup" rideStage
    ( Semigroupoid.do
      asks @"Destination" # edits @"Destination heard"
      confirmed @"Destination heard" $ says destinationHeardLine
      capture @"Destination heard" ) # stepped # inCase @"destination" rideStage
    ( asksWhich @"Car" $ OneOf.do
      option @"Standard"
      option @"Estate"
      option @"Minibus" ) # inCase @"ready" rideStage
    says rideLine
    ( Semigroupoid.do
      offers @"Book the ride" # provided @"ready" rideStage
      confirmed @"Book the ride" $ says confirmationLine
      working # action @"Book the ride" bookRide
      reports @"Ride booked" bookedLine ) # stepped
    ( Semigroupoid.do
      offers @"Take the addresses again" # providedAt @"taking" @"progress"
      working # action @"Take the addresses again" takeAgain
      capture @"Addresses cleared" ) # stepped
    ( Semigroupoid.do
      waits @"No answer" { ms: 20000.0 } # providedAt @"taking" @"progress"
      working # action @"No answer" askAgain
      reports @"Silence answered" silenceLine ) # stepped
    ( Semigroupoid.do
      loses @"Caller gone"
      working # action @"Caller gone" endCall
      capture @"Call ended" ) # stepped
  # looped # with blankRide # closed
