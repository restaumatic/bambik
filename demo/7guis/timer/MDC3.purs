module Timer.MDC3 (timer) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web (text, timed, timing)
import PUI.Web.MDC3 (body, bodyLarge, button', indeterminateLinearProgress, linearProgress, sliderLive)
import QualifiedDo.Semigroupoid as Semigroupoid
import Timer (elapsedFraction, progressLine, rerun, restarted, tenSecondFreshTimer, tickPeriod)

timer :: Effect Unit
timer =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      linearProgress elapsedFraction
      bodyLarge $ text progressLine ) # timed @"time" tickPeriod
    ( Semigroupoid.do
      Interaction.do
        sliderLive @"Duration" # edits @"Duration changed" # timing @"time"
        button' @"Reset" { icon: "replay" } # timing @"time"
      Transaction.do
        indeterminateLinearProgress # action @"Duration changed" rerun
        indeterminateLinearProgress # action @"Reset" restarted
      Conclusion.do
        capture @"Duration set"
        capture @"Timer restarted" ) # stepped
  # looped # with tenSecondFreshTimer # closed
