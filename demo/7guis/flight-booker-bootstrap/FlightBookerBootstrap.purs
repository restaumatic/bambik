module FlightBookerBootstrap (flightBookerBootstrap) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import FlightBookerLogic (bookingLine, bookingState, itinerarySettleTime, plannedTrip, returnLine, submit, tripType)
import PUI (action, debounced, forCases, mvu, required, blank)
import PUI.Web.Bootstrap (button, card, select, textField, toast)
import PUI.Web (choice)
import PUI.Web.HTML (body, inCase, p, shownWhen, staticChrome, staticText, text, textAs)
import QualifiedDo.Category as Category

flightBookerBootstrap :: Effect Unit
flightBookerBootstrap =
  body $
    card $ Category.do
      ( Category.do
          select @"Flight type" {}
            [ choice @"one-way", choice @"return" ] # required
          textField @"Start date (DD.MM.YYYY)" {}
          textField @"Return date (DD.MM.YYYY)" {} # inCase @"return" tripType
      ) # mvu plannedTrip
      ( Category.do
          ( p $ RecordToRecord.do
              staticChrome "⚠ "
              text @"problem" ) # shownWhen @"problem" bookingState
          ( p $ RecordToRecord.do
              staticChrome "A one-way flight on "
              text @"date" ) # shownWhen @"one-way" bookingState
          ( p $ RecordToRecord.do
              textAs @"itinerary" returnLine ) # shownWhen @"return" bookingState ) # debounced itinerarySettleTime
      button @"Book" {}
      blank # action (match { "Book": submit })
      toast # forCases bookingLine
