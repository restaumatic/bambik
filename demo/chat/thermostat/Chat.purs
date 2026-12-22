module Thermostat.Chat (thermostat) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Chat (offers, says, working)
import PUI.Chat.Claude (claudeChat)
import QualifiedDo.Semigroupoid as Semigroupoid
import Thermostat (heatingLine, mildEvening, turnDown, turnUp)

thermostat :: Effect Unit
thermostat =
  claudeChat $ Semigroupoid.do
    says heatingLine
    ( Semigroupoid.do
      AnyOf.do
        offers @"Warmer"
        offers @"Cooler"
      OneOf.do
        working # action @"Warmer" turnUp
        working # action @"Cooler" turnDown
      capture @"Heating changed" ) # stepped
  # looped # with mildEvening # closed
