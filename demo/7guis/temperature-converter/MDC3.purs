module TemperatureConverter.MDC3 (temperatureConverter) where

import Prelude (Unit, (#), ($))

import Effect (Effect)
import PUI (closed, looped, settled, with)
import PUI.Web.MDC3 (body, filledTextField)
import QualifiedDo.Semigroupoid as Semigroupoid
import TemperatureConverter (blankTemperatures, fromCelsius, fromFahrenheit)

temperatureConverter :: Effect Unit
temperatureConverter =
  body $ Semigroupoid.do
    filledTextField @"Celsius" # settled fromCelsius
    filledTextField @"Fahrenheit" # settled fromFahrenheit
  # looped # with blankTemperatures # closed
