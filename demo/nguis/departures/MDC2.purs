module Departures.MDC2 (departures) where

import Prelude (Unit, (#), ($))

import Departures (announce, clockPeriod, flightLine, updateLine)
import Effect (Effect)
import PUI (action, capture, closed, ticks)
import PUI.Web (text, timestamping)
import PUI.Web.MDC2 (body, body2, indeterminateLinearProgress, listItem, listItemCase)
import QualifiedDo.Semigroupoid as Semigroupoid

departures :: Effect Unit
departures =
  body $ Semigroupoid.do
    ticks @"Clock ticked" clockPeriod # timestamping @"time"
    indeterminateLinearProgress # action @"Clock ticked" announce
    listItemCase @"code" @"Flight announced" $ listItem $ text flightLine
    capture @"Flight announced"
    body2 $ text updateLine
  # closed
