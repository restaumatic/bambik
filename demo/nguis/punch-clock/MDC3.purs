module PunchClock.MDC3 (punchClock) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (text, timestamped, timestamping)
import PUI.Web.MDC3 (body, button, filledTextField, indeterminateLinearProgress, list, listItem, titleMedium)
import PunchClock (clockLine, clockPeriod, emptyShift, punchIn, punchLine, punches)
import QualifiedDo.Semigroupoid as Semigroupoid

punchClock :: Effect Unit
punchClock =
  body $ Semigroupoid.do
    filledTextField @"Name"
    ( titleMedium $ text clockLine ) # timestamped @"time" clockPeriod
    ( Semigroupoid.do
      button @"Punch in" # timestamping @"time"
      indeterminateLinearProgress # action @"Punch in" punchIn
      capture @"Punched in" ) # stepped
    ( list @"number" punches $ listItem $ text punchLine ) # timestamped @"time" clockPeriod
  # looped # with emptyShift # closed
