module Stopwatch.MDC3 (stopwatch) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Effect (Effect)
import PUI (actedOf, action, capture, closed, looped, stepped, with)
import PUI.Web (providedAt, text, timed, timing)
import PUI.Web.HTML (li, ul)
import PUI.Web.MDC3 (body, button', displaySmall, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid
import Stopwatch (beginTiming, clearStopwatch, elapsedLine, haltTiming, lapLine, lapRows, recordLap, tickPeriod, zeroedStopwatch)

stopwatch :: Effect Unit
stopwatch =
  body $ Semigroupoid.do
    ( displaySmall $ text elapsedLine ) # timed @"time" tickPeriod
    ( Semigroupoid.do
      Interaction.do
        button' @"Start" { icon: "play_arrow" } # timing @"time" # providedAt @"halted" @"phase"
        button' @"Stop" { icon: "stop" } # timing @"time" # providedAt @"timing" @"phase"
        button' @"Lap" { icon: "flag" } # timing @"time" # providedAt @"timing" @"phase"
        button' @"Reset" { icon: "replay" } # providedAt @"halted" @"phase"
      Transaction.do
        indeterminateLinearProgress # action @"Start" beginTiming
        indeterminateLinearProgress # action @"Stop" haltTiming
        indeterminateLinearProgress # action @"Lap" recordLap
        indeterminateLinearProgress # action @"Reset" clearStopwatch
      Conclusion.do
        capture @"Timing switched"
        capture @"Lap recorded"
        capture @"Stopwatch cleared" ) # stepped
    ul $ ( li $ text lapLine ) # actedOf @"number" lapRows
  # looped # with zeroedStopwatch # closed
