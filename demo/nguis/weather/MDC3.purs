module Weather.MDC3 (weather) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import PUI (acknowledged, action, capture, closed, continued, looped, stepped, with)
import PUI.Web (captioned, text)
import PUI.Web.MDC3 (body, bodyLarge, bodySmall, displayLarge, headlineMedium, indeterminateLinearProgress, listOf', modal)
import QualifiedDo.Semigroupoid as Semigroupoid
import Weather (asForecast, cityLine, conditionLine, fetchReport, forecastRequests, heatLine, humidityWindLine, isCurrent, maintenanceLine, offlineLine, servedLine, temperatureLine, warningLine, warsawBulletin)

weather :: Effect Unit
weather =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      listOf' @"Forecast requested" @"request" @"requested" { selected: isCurrent } forecastRequests $ text cityLine
      bodySmall $ captioned "Fetching the forecast…" indeterminateLinearProgress # action @"Forecast requested" fetchReport
      ( VariantToVariant.do
        modal @"Station offline" $ bodyLarge $ text offlineLine
        modal @"Station under maintenance" $ bodyLarge $ text maintenanceLine ) # acknowledged
      ( VariantToVariant.do
        modal @"Weather warning" $ bodyLarge $ text warningLine
        modal @"Heat warning" $ bodyLarge $ text heatLine ) # continued asForecast
      capture @"Forecast fetched" ) # stepped
    displayLarge $ text temperatureLine
    headlineMedium $ text conditionLine
    bodyLarge $ text humidityWindLine
    bodySmall $ text servedLine
  # looped # with warsawBulletin # closed
