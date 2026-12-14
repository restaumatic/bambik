module Scoreboard.MDC3 (scoreboard) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import PUI (actedAt, action, capture, closed, looped, stepped, ticks, with)
import PUI.Web (text, timestamping)
import PUI.Web.MDC3 (body, bodyMedium, indeterminateLinearProgress, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid
import Scoreboard (clockPeriod, emptyBoard, goalScored, scoreLine, summaryLine)

scoreboard :: Effect Unit
scoreboard =
  body $ Semigroupoid.do
    list $ ( listItem $ text scoreLine ) # actedAt @"team" @"scores"
    bodyMedium $ text summaryLine
    ( Semigroupoid.do
      ticks @"Clock ticked" clockPeriod # timestamping @"time"
      indeterminateLinearProgress # action @"Clock ticked" goalScored
      capture @"Goal scored" ) # stepped
  # looped # with emptyBoard # closed
