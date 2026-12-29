module Departures.MDC3 (departures) where

import Prelude (Unit, (#), ($))

import Departures (announce, clockPeriod, flightLine, updateLine)
import Effect (Effect)
import PUI (action, capture, closed, focusItemCase, ticks)
import PUI.Web (text, timestamping)
import PUI.Web.MDC3 (body, bodyMedium, indeterminateLinearProgress, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid

departures :: Effect Unit
departures =
  body $ Semigroupoid.do
    ticks @"Clock ticked" clockPeriod # timestamping @"time"
    indeterminateLinearProgress # action @"Clock ticked" announce
    list $ ( listItem $ text flightLine ) # focusItemCase @"code" @"Flight announced"
    capture @"Flight announced"
    bodyMedium $ text updateLine
  # closed
