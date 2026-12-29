module PunchClock.MDC2 (punchClock) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import PUI (focusArrayOf, action, capture, closed, looped, stepped, with)
import PUI.Web (text, timestamped, timestamping)
import PUI.Web.MDC2 (body, button, filledTextField, headline6, indeterminateLinearProgress, list, listItem)
import PunchClock (clockLine, clockPeriod, emptyShift, punchIn, punchLine, punches)
import QualifiedDo.Semigroupoid as Semigroupoid

punchClock :: Effect Unit
punchClock =
  body $ Semigroupoid.do
    filledTextField @"Name"
    ( headline6 $ text clockLine ) # timestamped @"time" clockPeriod
    ( Semigroupoid.do
      button @"Punch in" # timestamping @"time"
      indeterminateLinearProgress # action @"Punch in" punchIn
      capture @"Punched in" ) # stepped
    ( list $ ( listItem $ text punchLine ) # focusArrayOf @"number" punches ) # timestamped @"time" clockPeriod
  # looped # with emptyShift # closed
