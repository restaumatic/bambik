module Thermostat.Chat (thermostat) where

import Prelude ((#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Chat (Session, body, button, heading, text, working)
import QualifiedDo.Semigroupoid as Semigroupoid
import Thermostat (heatingLine, mildEvening, turnDown, turnUp)

thermostat :: Effect Session
thermostat =
  body $ Semigroupoid.do
    heading $ text heatingLine
    ( Semigroupoid.do
      AnyOf.do
        button @"Warmer"
        button @"Cooler"
      OneOf.do
        working # action @"Warmer" turnUp
        working # action @"Cooler" turnDown
      capture @"Heating changed" ) # stepped
  # looped # with mildEvening # closed
