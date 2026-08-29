module FlightBookerFluent (flightBookerFluent) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import FlightBookerLogic (bookingLine, bookingState, itinerarySettleTime, plannedTrip, returnLine, submit, tripType)
import PUI (action, debounced, forCases, mvu, required, blank)
import PUI.Web.Fluent (body1, button, card, dropdown, messageBar, textField)
import PUI.Web (choice)
import PUI.Web.HTML (body, inCase, shownWhen, staticChrome, staticText, text, textAs)
import QualifiedDo.Category as Category

flightBookerFluent :: Effect Unit
flightBookerFluent =
  body $
    card $ Category.do
      ( Category.do
          dropdown @"Flight type" {}
            [ choice @"one-way", choice @"return" ] # required
          textField @"Start date (DD.MM.YYYY)" {}
          textField @"Return date (DD.MM.YYYY)" {} # inCase @"return" tripType
      ) # mvu plannedTrip
      ( Category.do
          ( body1 $ RecordToRecord.do
              staticChrome "⚠ "
              text @"problem" ) # shownWhen @"problem" bookingState
          ( body1 $ RecordToRecord.do
              staticChrome "A one-way flight on "
              text @"date" ) # shownWhen @"one-way" bookingState
          ( body1 $ RecordToRecord.do
              textAs @"itinerary" returnLine ) # shownWhen @"return" bookingState ) # debounced itinerarySettleTime
      button @"Book" {}
      blank # action (match { "Book": submit })
      messageBar # forCases bookingLine
