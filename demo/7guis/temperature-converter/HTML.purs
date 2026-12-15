module TemperatureConverter.HTML (temperatureConverter) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web (staticText)
import PUI.Web.HTML (body, div, indeterminateLinearProgress, input, label, p)
import QualifiedDo.Semigroupoid as Semigroupoid
import TemperatureConverter (blankTemperatures, fromCelsius, fromFahrenheit)

temperatureConverter :: Effect Unit
temperatureConverter =
  body $ div $
    ( Semigroupoid.do
      Interaction.do
        ( p $ label $ Semigroupoid.do
          staticText "°C "
          input @"Celsius" "text" ) # edits @"Celsius edited"
        ( p $ label $ Semigroupoid.do
          staticText "°F "
          input @"Fahrenheit" "text" ) # edits @"Fahrenheit edited"
      Transaction.do
        indeterminateLinearProgress # action @"Celsius edited" fromCelsius
        indeterminateLinearProgress # action @"Fahrenheit edited" fromFahrenheit
      capture @"Converted" ) # stepped
  # looped # with blankTemperatures # closed
