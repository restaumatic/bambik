module TemperatureConverter (Temperatures, blankTemperatures, fromCelsius, fromFahrenheit) where

import Prelude (pure, show, ($), (*), (+), (-), (/))

import Effect.Aff (Aff)

import Data.Maybe (Maybe(..))
import Data.Number (fromString)

type Temperatures = { "Celsius" :: String, "Fahrenheit" :: String }

blankTemperatures :: Temperatures
blankTemperatures = { "Celsius": "", "Fahrenheit": "" }

fromCelsius :: Temperatures -> Aff [ "Converted" :: Temperatures ]
fromCelsius r = pure $ ."Converted" $ case fromString r."Celsius" of
  Just c -> r { "Fahrenheit" = show (fahrenheitOf c) }
  Nothing -> r

fromFahrenheit :: Temperatures -> Aff [ "Converted" :: Temperatures ]
fromFahrenheit r = pure $ ."Converted" $ case fromString r."Fahrenheit" of
  Just f -> r { "Celsius" = show (celsiusOf f) }
  Nothing -> r

fahrenheitOf :: Number -> Number
fahrenheitOf c = c * 9.0 / 5.0 + 32.0

celsiusOf :: Number -> Number
celsiusOf f = (f - 32.0) * 5.0 / 9.0
