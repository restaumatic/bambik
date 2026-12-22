module TableBooking.Chat (tableBooking) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, inCaseAt, looped, provided, providedAt, stepped, with)
import PUI.Chat (asks, asksAbout, asksWhether, asksWhich, confirmed, offers, option, reports, says, topic, working)
import PUI.Chat.Claude (claudeChat)
import QualifiedDo.Semigroupoid as Semigroupoid
import TableBooking (blankBooking, bookTable, bookedLine, bookingLine, bookingStage, confirmationLine, startAnother)

tableBooking :: Effect Unit
tableBooking =
  claudeChat $ Semigroupoid.do
    topic "Table booking"
    ( Semigroupoid.do
      asks @"Name"
      asksAbout @"Table" $ Semigroupoid.do
        asksWhich @"Guests" $ OneOf.do
          option @"2"
          option @"4"
          option @"6"
        asksWhich @"Time" $ OneOf.do
          option @"18:00"
          option @"19:30"
          option @"21:00"
        asksWhether @"By the window" ) # inCaseAt @"open" @"progress"
    says bookingLine
    ( Semigroupoid.do
      AnyOf.do
        offers @"Book the table" # provided @"ready" bookingStage
        offers @"Book another table" # providedAt @"booked" @"progress"
      confirmed @"Book the table" $ says confirmationLine
      OneOf.do
        working # action @"Book the table" bookTable
        working # action @"Book another table" startAnother
      EachOf.do
        reports @"Table booked" bookedLine
        capture @"Booking cleared" ) # stepped
  # looped # with blankBooking # closed
