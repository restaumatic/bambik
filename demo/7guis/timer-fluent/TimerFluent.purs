module TimerFluent (timerFluent) where

import Prelude ((#), ($), Unit, const, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (every, muted, mvu, projected, projection, updated, with)
import PUI.Web.Fluent (body1, button, card, progressBar, slider)
import PUI.Web.HTML (shown, body, staticText, text, textAs)
import QualifiedDo.Category as Category
import TimerLogic (elapsedLine, fraction, nothingElapsed, tenSecondFreshTimer, tick, tickPeriod)

timerFluent :: Effect Unit
timerFluent =
  body $
    card $ ( Category.do
        ( RecordToRecord.do
            progressBar @"fraction" # projected fraction
            body1 RecordToRecord.do
              textAs @"elapsedLine" elapsedLine ) # muted
        slider @"Duration" {}
        every tickPeriod tick
        button @"Reset" {} # with nothingElapsed # updated (match { "Reset": const })
    ) # mvu tenSecondFreshTimer
