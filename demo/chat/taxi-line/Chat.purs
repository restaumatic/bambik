module TaxiLine.Chat (taxiLine) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, inCaseAt, looped, provided, providedAt, stepped, with)
import PUI.Chat (asks, asksWhich, confirmed, loses, offers, option, reports, says, topic, waits, working)
import PUI.Chat.Claude (claudeChat)
import QualifiedDo.Semigroupoid as Semigroupoid
import TaxiLine (askAgain, askedAgainLine, blankRide, bookRide, bookedLine, closedLine, confirmationLine, endCall, rideLine, rideStage)

taxiLine :: Effect Unit
taxiLine =
  claudeChat $ Semigroupoid.do
    topic "Taxi line"
    ( Semigroupoid.do
      asks @"Pickup"
      asks @"Destination"
      asksWhich @"Car" $ OneOf.do
        option @"Standard"
        option @"Estate"
        option @"Minibus" ) # inCaseAt @"taking" @"progress"
    says rideLine
    ( Semigroupoid.do
      AnyOf.do
        offers @"Book the ride" # provided @"ready" rideStage
        waits @"No answer" { ms: 20000.0 } # providedAt @"taking" @"progress"
        loses @"Caller gone"
      confirmed @"Book the ride" $ says confirmationLine
      OneOf.do
        working # action @"Book the ride" bookRide
        working # action @"No answer" askAgain
        working # action @"Caller gone" endCall
      EachOf.do
        reports @"Ride booked" bookedLine
        reports @"Asked again" askedAgainLine
        reports @"Line closed" closedLine
        capture @"Call ended" ) # stepped
  # looped # with blankRide # closed
