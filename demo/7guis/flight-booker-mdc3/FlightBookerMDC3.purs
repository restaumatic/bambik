module FlightBookerMDC3 (flightBookerMDC3) where

import Prelude (Unit, identity, (#), ($))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import FlightBookerViewModel (bookedLine, itinerary, itinerarySettleTime, plannedTrip, rejectedLine, storeTrip, submit)
import PUI (action, atCase, debounced, edits, folded, into, looping, observed, stepping, steppingWith)
import PUI.Web ((<+>), choice, copy, inCase, shownWhen)
import PUI.Web.MDC3 (body, bodyLarge, button, filledTextField, indeterminateLinearProgress, select, snackbar)
import QualifiedDo.Semigroupoid as Semigroupoid

flightBookerMDC3 :: Effect Unit
flightBookerMDC3 =
  body $
    ( Semigroupoid.do
      folded plannedTrip
      RecordToRecord.do
        _."Flight type" # into @"Flight type"
        _."Start date (DD.MM.YYYY)" # into @"Start date (DD.MM.YYYY)"
        _."Return date (DD.MM.YYYY)" # into @"Return date (DD.MM.YYYY)"
        itinerary # into @"itinerary"
      RecordToVariant.do
        ( Semigroupoid.do
          select @"Flight type" {}
            (choice @"one-way" <+> choice @"return")
          filledTextField @"Start date (DD.MM.YYYY)" {}
          filledTextField @"Return date (DD.MM.YYYY)" {} # inCase @"return" _."Flight type"
          bodyLarge (copy @"line") # shownWhen @"problem" _.itinerary
          bodyLarge (copy @"line") # shownWhen @"one-way" _.itinerary
          bodyLarge (copy @"line") # shownWhen @"return" _.itinerary ) # edits # debounced itinerarySettleTime
        button @"Book" { icon: "flight_takeoff" }
      VariantToVariant.do
        storeTrip # steppingWith @"edited"
        ( Semigroupoid.do
          indeterminateLinearProgress @"Booking flight" # action submit # atCase @"Book"
          ( VariantToRecord.do
            snackbar @"booked" bookedLine
            snackbar @"rejected" rejectedLine ) # observed
          VariantToVariant.do
            identity # stepping @"booked"
            identity # stepping @"rejected" )
    ) # looping
