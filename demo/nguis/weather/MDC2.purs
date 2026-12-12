module Weather.MDC2 (weather) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import PUI (acknowledged, action, closed, continued, foldInto, looped, stepped, with)
import PUI.Web (captioned, text)
import PUI.Web.MDC2 (body, body1, caption, headline1, headline5, indeterminateLinearProgress, listOf', modal)
import QualifiedDo.Semigroupoid as Semigroupoid
import Weather (asForecast, cityLine, conditionLine, fetchReport, forecastRequests, heatLine, humidityWindLine, isCurrent, maintenanceLine, offlineLine, rememberReport, servedLine, temperatureLine, warningLine, warsawBulletin)

weather :: Effect Unit
weather =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      listOf' @"Forecast requested" @"request" { selected: isCurrent } forecastRequests $ text cityLine
      caption $ captioned "Fetching the forecast…" indeterminateLinearProgress # action @"Forecast requested" fetchReport
      ( VariantToVariant.do
        modal @"Station offline" $ body1 $ text offlineLine
        modal @"Station under maintenance" $ body1 $ text maintenanceLine ) # acknowledged
      ( VariantToVariant.do
        modal @"Weather warning" $ body1 $ text warningLine
        modal @"Heat warning" $ body1 $ text heatLine ) # continued asForecast
      foldInto @"Forecast fetched" rememberReport ) # stepped
    headline1 $ text temperatureLine
    headline5 $ text conditionLine
    body1 $ text humidityWindLine
    caption $ text servedLine
  # looped # with warsawBulletin # closed
