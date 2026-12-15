module TemperatureConverter.MDC2 (temperatureConverter) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web.MDC2 (body, filledTextField, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid
import TemperatureConverter (blankTemperatures, fromCelsius, fromFahrenheit)

temperatureConverter :: Effect Unit
temperatureConverter =
  body $
    ( Semigroupoid.do
      Interaction.do
        filledTextField @"Celsius" # edits @"Celsius edited"
        filledTextField @"Fahrenheit" # edits @"Fahrenheit edited"
      Transaction.do
        indeterminateLinearProgress # action @"Celsius edited" fromCelsius
        indeterminateLinearProgress # action @"Fahrenheit edited" fromFahrenheit
      capture @"Converted" ) # stepped
  # looped # with blankTemperatures # closed
