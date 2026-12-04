module Timer.Bootstrap (timer) where

import Prelude ((#), ($), Unit)

import Effect (Effect)
import PUI (closed, foldInto, looped, settled, stepped, with)
import PUI.Web (text, timed, timing, timingEdits)
import PUI.Web.Bootstrap (body, button, progress, sliderLive)
import PUI.Web.HTML (p)
import QualifiedDo.Semigroupoid as Semigroupoid
import Timer (elapsedFraction, progressLine, rerun, restarted, tenSecondFreshTimer, tickPeriod)

timer :: Effect Unit
timer =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      progress elapsedFraction
      p $ text progressLine ) # timed @"time" tickPeriod
    sliderLive @"Duration" # timingEdits @"changed" # settled rerun
    ( Semigroupoid.do
      button @"Reset" # timing @"time"
      foldInto @"Reset" restarted ) # stepped
  # looped # with tenSecondFreshTimer # closed
