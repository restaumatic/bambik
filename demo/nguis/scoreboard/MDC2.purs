module Scoreboard.MDC2 (scoreboard) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import PUI (action, closed, ticks)
import PUI.Web (text, timestamping)
import PUI.Web.MDC2 (body, body2, indeterminateLinearProgress, listArrayCase, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid
import Scoreboard (clockPeriod, goalScored, scoreLine, summaryLine)

scoreboard :: Effect Unit
scoreboard =
  body $ Semigroupoid.do
    ticks @"Clock ticked" clockPeriod # timestamping @"time"
    indeterminateLinearProgress # action @"Clock ticked" goalScored
    listArrayCase @"team" @"Goal scored" @"scores" $ listItem $ text scoreLine
    body2 $ text summaryLine
  # closed
