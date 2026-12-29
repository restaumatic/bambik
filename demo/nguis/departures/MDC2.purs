module Departures.MDC2 (departures) where

import Prelude (Unit, (#), ($))

import Departures (announce, clockPeriod, flightLine, updateLine)
import Effect (Effect)
import PUI (action, capture, closed, focusItemCase, ticks)
import PUI.Web (text, timestamping)
import PUI.Web.MDC2 (body, body2, indeterminateLinearProgress, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid

departures :: Effect Unit
departures =
  body $ Semigroupoid.do
    ticks @"Clock ticked" clockPeriod # timestamping @"time"
    indeterminateLinearProgress # action @"Clock ticked" announce
    list $ ( listItem $ text flightLine ) # focusItemCase @"code" @"Flight announced"
    capture @"Flight announced"
    body2 $ text updateLine
  # closed
