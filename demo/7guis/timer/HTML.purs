module Timer.HTML (timer) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web (staticText, text, timed, timing)
import PUI.Web.HTML (body, button, div, indeterminateLinearProgress, label, p, progress, rangeInput)
import QualifiedDo.Semigroupoid as Semigroupoid
import Timer (elapsedFraction, progressLine, rerun, restarted, tenSecondFreshTimer, tickPeriod)

timer :: Effect Unit
timer =
  body $ div $ Semigroupoid.do
    ( Semigroupoid.do
      progress elapsedFraction
      p $ text progressLine ) # timed @"time" tickPeriod
    ( Semigroupoid.do
      AnyOf.do
        ( p $ label $ Semigroupoid.do
          staticText "Duration "
          rangeInput @"Duration" ) # edits @"Duration changed" # timing @"time"
        button @"Reset" # timing @"time"
      OneOf.do
        indeterminateLinearProgress # action @"Duration changed" rerun
        indeterminateLinearProgress # action @"Reset" restarted
      EachOf.do
        capture @"Duration set"
        capture @"Timer restarted" ) # stepped
  # looped # with tenSecondFreshTimer # closed
