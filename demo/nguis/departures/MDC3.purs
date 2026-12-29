module Departures.MDC3 (departures) where

import Prelude (Unit, (#), ($))

import Departures (announce, boardLine, clockPeriod, flightLine, statusLine)
import Effect (Effect)
import PUI (accumulatedOn, action, closed, dispatchedOn, ticks)
import PUI.Web (text, timestamping)
import PUI.Web.MDC3 (body, bodyMedium, indeterminateLinearProgress, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid

departures :: Effect Unit
departures =
  body $ Semigroupoid.do
    ticks @"Clock ticked" clockPeriod # timestamping @"time"
    indeterminateLinearProgress # action @"Clock ticked" announce
    list $ ( listItem $ text statusLine ) # dispatchedOn @"status" @"Flight announced"
    list $ ( listItem $ text flightLine ) # accumulatedOn @"code" @"Flight announced" @"board"
    bodyMedium $ text boardLine
  # closed
