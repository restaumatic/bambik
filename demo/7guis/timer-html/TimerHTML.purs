module TimerHTML (timerHTML) where

import Prelude ((#), ($), Unit, const, identity, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (every, projection, mvu, projected, toCase, updated, with)
import PUI.Web.HTML (shown, body, button, div, label, p, progress, rangeInput, staticText, text)
import QualifiedDo.Category as Category
import TimerLogic (fraction, nothingElapsed, tenSecondFreshTimer, tick, tickPeriod, wholeSeconds)

timerHTML :: Effect Unit
timerHTML =
  body $ div $ ( Category.do
      ( RecordToRecord.do
          progress @"fraction" # projected fraction
          p RecordToRecord.do
            text @"elapsed" (show <<< _.elapsed)
            staticText "s / "
            text @"Duration" (wholeSeconds <<< _."Duration")
            staticText "s" ) # shown
      p ( label $ Category.do
          (staticText "Duration ") # shown
          rangeInput @"Duration" )
      every tickPeriod tick
      button (staticText "Reset") # with nothingElapsed # toCase @"reset" identity # updated (match { reset: const })
  ) # mvu tenSecondFreshTimer
