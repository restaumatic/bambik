module TimerShoelace (timerShoelace) where

import Prelude ((#), ($), Unit, const, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (every, muted, mvu, projected, projection, updated, with)
import PUI.Web.HTML (shown, body, p, staticText, text, textAs)
import PUI.Web.Shoelace (button, card, progressBar, sliderLive)
import QualifiedDo.Category as Category
import TimerLogic (elapsedLine, fraction, nothingElapsed, tenSecondFreshTimer, tick, tickPeriod)

timerShoelace :: Effect Unit
timerShoelace =
  body $
    card $ ( Category.do
        ( RecordToRecord.do
            progressBar @"fraction" # projected fraction
            p RecordToRecord.do
              textAs @"elapsedLine" elapsedLine ) # shown
        sliderLive @"Duration" {}
        every tickPeriod tick
        button @"Reset" {} # with nothingElapsed # updated (match { "Reset": const })
    ) # mvu tenSecondFreshTimer
