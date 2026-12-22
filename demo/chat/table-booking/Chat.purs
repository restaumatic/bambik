module TableBooking.Chat (tableBooking) where

import Prelude ((#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Chat (Session, body, button, checkbox, confirmed, heading, inCaseAt, paragraph, provided, providedAt, radio, radiogroup, staticText, status, text, textbox, working)
import QualifiedDo.Semigroupoid as Semigroupoid
import TableBooking (blankBooking, bookTable, bookingLine, bookingStage, confirmationLine, startAnother)

tableBooking :: Effect Session
tableBooking =
  body $ Semigroupoid.do
    heading $ staticText "Table booking"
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
  # looped # with blankBooking # closed
