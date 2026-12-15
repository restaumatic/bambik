module Ticker.MDC2 (ticker) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, ticks, with)
import PUI.Web (inCaseAt, providedAt, text)
import PUI.Web.MDC2 (body, body1, button', headline6, indeterminateLinearProgress, snackbar)
import QualifiedDo.Semigroupoid as Semigroupoid
import Ticker (closedTicker, fetchQuote, phaseLine, quoteLine, stepAway, tick, tickLine, tickPeriod, watch)

ticker :: Effect Unit
ticker =
  body $ Semigroupoid.do
    headline6 $ text phaseLine
    body1 $ text tickLine
    body1 $ text quoteLine
    ( Semigroupoid.do
      AnyOf.do
        button' @"Watch" { icon: "visibility" } # providedAt @"away" @"phase"
        button' @"Step away" { icon: "visibility_off" } # providedAt @"watching" @"phase"
        ticks @"Clock ticked" tickPeriod # providedAt @"watching" @"phase"
      OneOf.do
        indeterminateLinearProgress # action @"Watch" watch
        indeterminateLinearProgress # action @"Step away" stepAway
        indeterminateLinearProgress # action @"Clock ticked" tick
      EachOf.do
        capture @"Watch switched"
        capture @"Clock advanced" ) # stepped
    ( Semigroupoid.do
      button' @"Fetch quote" { icon: "download" }
      indeterminateLinearProgress # action @"Fetch quote" fetchQuote
      snackbar @"Quote fetched" ) # stepped # inCaseAt @"watching" @"phase"
  # looped # with closedTicker # closed
