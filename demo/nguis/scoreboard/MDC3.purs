module Scoreboard.MDC3 (scoreboard) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import PUI (accumulatedOn, action, closed, ticks)
import PUI.Web (text, timestamping)
import PUI.Web.MDC3 (body, bodyMedium, indeterminateLinearProgress, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid
import Scoreboard (clockPeriod, goalScored, scoreLine, summaryLine)

scoreboard :: Effect Unit
scoreboard =
  body $ Semigroupoid.do
    ticks @"Clock ticked" clockPeriod # timestamping @"time"
    indeterminateLinearProgress # action @"Clock ticked" goalScored
    list $ ( listItem $ text scoreLine ) # accumulatedOn @"team" @"Goal scored" @"scores"
    bodyMedium $ text summaryLine
  # closed
