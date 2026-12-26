module TaxiLine.Call (taxiLine) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, edits, inCase, looped, provided, providedAt, stepped, with)
import PUI.Chat (asks, asksWhich, confirmed, offers, option, reports, says, topic, working)
import PUI.Chat.Call (loses, waits)
import PUI.Chat.Claude (claudeCall)
import QualifiedDo.Semigroupoid as Semigroupoid
import TaxiLine (askAgain, askedAgainLine, blankRide, bookRide, bookedLine, closedLine, confirmationLine, destinationHeardLine, endCall, pickupHeardLine, rideLine, rideStage, takeAgain)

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
      AnyOf.do
        offers @"Book the ride" # provided @"ready" rideStage
        offers @"Take the addresses again" # providedAt @"taking" @"progress"
        waits @"No answer" { ms: 20000.0 } # providedAt @"taking" @"progress"
        loses @"Caller gone"
      confirmed @"Book the ride" $ says confirmationLine
      OneOf.do
        working # action @"Book the ride" bookRide
        working # action @"Take the addresses again" takeAgain
        working # action @"No answer" askAgain
        working # action @"Caller gone" endCall
      EachOf.do
        reports @"Ride booked" bookedLine
        reports @"Asked again" askedAgainLine
        reports @"Line closed" closedLine
        capture @"Addresses cleared"
        capture @"Call ended" ) # stepped
  # looped # with blankRide # closed
