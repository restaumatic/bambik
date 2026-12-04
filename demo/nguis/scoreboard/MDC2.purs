module Scoreboard.MDC2 (scoreboard) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import PUI (actedAt, closed, foldInto, looped, stepped, ticks, with)
import PUI.Web (text, timestamping)
import PUI.Web.MDC2 (body, body2, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid
import Scoreboard (clockPeriod, emptyBoard, goalScored, scoreLine, summaryLine)

scoreboard :: Effect Unit
scoreboard =
  body $ Semigroupoid.do
    list $ ( listItem $ text scoreLine ) # actedAt @"team" @"scores"
    body2 $ text summaryLine
    ( Semigroupoid.do
      ticks @"Clock ticked" clockPeriod # timestamping @"time"
      foldInto @"Clock ticked" goalScored ) # stepped
  # looped # with emptyBoard # closed
