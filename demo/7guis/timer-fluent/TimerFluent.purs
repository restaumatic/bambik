module TimerFluent (timerFluent) where

import Prelude ((#), ($), Unit, const, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (every, projection, mvu, projected, updated, with)
import PUI.Web.Fluent (body1, button, card, progressBar, slider)
import PUI.Web.HTML (shown, body, staticText, text)
import QualifiedDo.Category as Category
import TimerLogic (fraction, nothingElapsed, tenSecondFreshTimer, tick, tickPeriod, wholeSeconds)

timerFluent :: Effect Unit
timerFluent =
  body $
    card $ ( Category.do
        ( RecordToRecord.do
            progressBar @"fraction" # projected fraction
            body1 RecordToRecord.do
              text @"elapsed" (show <<< _.elapsed)
              staticText "s / "
              text @"Duration" (wholeSeconds <<< _."Duration")
              staticText "s" ) # shown
        slider @"Duration" {}
        every tickPeriod tick
        button @"Reset" {} # with nothingElapsed # updated (match { "Reset": const })
    ) # mvu tenSecondFreshTimer
