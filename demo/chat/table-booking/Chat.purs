module TableBooking.Chat (tableBooking) where

import Prelude ((#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (actedAt, action, capture, closed, edits, looped, stepped, with)
import PUI.Chat (Session, body, button, checkbox, confirmed, group, heard, inCaseAt, item, list, paragraph, provided, providedAt, radio, radiogroup, said, status, text, textbox, working)
import QualifiedDo.Semigroupoid as Semigroupoid
import TableBooking (bookTable, bookingLine, bookingStage, confirmationLine, guestSpoke, quietEvening, remarkLine, startAnother, youSpoke)

tableBooking :: Effect Session
tableBooking =
  body $ Semigroupoid.do
    group @"Conversation" $ Semigroupoid.do
      list $
        ( item $ text remarkLine ) # actedAt @"nth" @"remarks"
      ( Semigroupoid.do
        AnyOf.do
          heard @"Guest" # edits @"Guest spoke"
          said @"You" # edits @"You spoke"
        OneOf.do
          working # action @"Guest spoke" guestSpoke
          working # action @"You spoke" youSpoke
        capture @"Remark noted" ) # stepped
    group @"Booking" $ Semigroupoid.do
      ( Semigroupoid.do
        textbox @"Name"
        radiogroup @"Guests" $ OneOf.do
          radio @"Two"
          radio @"Four"
          radio @"Six"
        radiogroup @"Time" $ OneOf.do
          radio @"18:00"
          radio @"19:30"
          radio @"21:00"
        checkbox @"By the window" ) # inCaseAt @"open" @"progress"
      paragraph $ text bookingLine
      ( Semigroupoid.do
        AnyOf.do
          button @"Book the table" # provided @"ready" bookingStage
          button @"Book another table" # providedAt @"booked" @"progress"
        confirmed @"Book the table" $ paragraph $ text confirmationLine
        OneOf.do
          working # action @"Book the table" bookTable
          working # action @"Book another table" startAnother
        EachOf.do
          status @"Table booked"
          capture @"Booking cleared" ) # stepped
  # looped # with quietEvening # closed
