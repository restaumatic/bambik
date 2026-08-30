module TimerMDC3 (timerMDC3) where

import Prelude ((#), ($), Unit, const, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (every, muted, mvu, projected, projection, updated, with)
import PUI.Web.HTML (shown, body, staticText, text, textAs)
import PUI.Web.MDC3 (bodyLarge, button, card, elevation5, linearProgress, sliderLive)
import QualifiedDo.Category as Category
import TimerLogic (elapsedLine, fraction, nothingElapsed, tenSecondFreshTimer, tick, tickPeriod)

timerMDC3 :: Effect Unit
timerMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          ( RecordToRecord.do
              linearProgress @"fraction" # projected fraction
              bodyLarge RecordToRecord.do
                textAs @"elapsedLine" elapsedLine ) # shown
          sliderLive @"Duration" {}
          every tickPeriod tick
          button @"Reset" { icon: "replay" } # with nothingElapsed # updated (match { "Reset": const })
      ) # mvu tenSecondFreshTimer
