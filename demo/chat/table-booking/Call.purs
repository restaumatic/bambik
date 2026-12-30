module TableBooking.Call (tableBooking) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, edits, inCase, inCaseAt, looped, provided, providedAt, stepped, with)
import PUI.Chat (asks, asksAbout, asksWhether, asksWhich, confirmed, offers, option, reports, says, topic, working)
import PUI.Chat.Call (loses, waits)
import PUI.Chat.Claude (claudeCall)
import QualifiedDo.Semigroupoid as Semigroupoid
import TableBooking (askAgain, askedAgainLine, blankBooking, bookTable, bookedLine, bookingLine, bookingStage, confirmationLine, endCall, nameHeardLine, silenceStage, startAnother)

tableBooking :: Effect Unit
tableBooking =
  claudeCall $ Semigroupoid.do
    topic "Table booking"
    ( Semigroupoid.do
      asks @"Name" # edits @"Name heard"
      confirmed @"Name heard" $ says nameHeardLine
      capture @"Name heard" ) # stepped # inCaseAt @"open" @"progress"
    ( asksAbout @"Table" $ Semigroupoid.do
      asksWhich @"Guests" $ OneOf.do
        option @"2"
        option @"4"
        option @"6"
      asksWhich @"Time" $ OneOf.do
        option @"18:00"
        option @"19:30"
        option @"21:00"
      asksWhether @"By the window" ) # inCase @"ready" bookingStage
    says bookingLine
    ( Semigroupoid.do
      offers @"Book the table" # provided @"ready" bookingStage
      confirmed @"Book the table" $ says confirmationLine
      working # action @"Book the table" bookTable
      reports @"Table booked" bookedLine ) # stepped
    ( Semigroupoid.do
      offers @"Book another table" # providedAt @"booked" @"progress"
      working # action @"Book another table" startAnother
      capture @"Booking cleared" ) # stepped
    ( Semigroupoid.do
      waits @"No answer" { ms: 20000.0 } # provided @"asked" silenceStage
      working # action @"No answer" askAgain
      reports @"Asked again" askedAgainLine ) # stepped
    ( Semigroupoid.do
      loses @"Caller gone"
      working # action @"Caller gone" endCall
      capture @"Call ended" ) # stepped
  # looped # with blankBooking # closed
