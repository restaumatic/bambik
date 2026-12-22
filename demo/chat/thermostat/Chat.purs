module Thermostat.Chat (thermostat) where

import Prelude ((#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (actedAt, action, capture, closed, edits, looped, stepped, with)
import PUI.Chat (Session, body, button, group, heard, item, list, paragraph, said, text, working)
import QualifiedDo.Semigroupoid as Semigroupoid
import Thermostat (heatingLine, mildEvening, remarkLine, residentSpoke, turnDown, turnUp, youSpoke)

thermostat :: Effect Session
thermostat =
  body $ Semigroupoid.do
    group @"Conversation" $ Semigroupoid.do
      list $
        ( item $ text remarkLine ) # actedAt @"nth" @"remarks"
      ( Semigroupoid.do
        AnyOf.do
          heard @"Resident" # edits @"Resident spoke"
          said @"You" # edits @"You spoke"
        OneOf.do
          working # action @"Resident spoke" residentSpoke
          working # action @"You spoke" youSpoke
        capture @"Remark noted" ) # stepped
    group @"Heating" $ Semigroupoid.do
      paragraph $ text heatingLine
      ( Semigroupoid.do
        AnyOf.do
          button @"Warmer"
          button @"Cooler"
        OneOf.do
          working # action @"Warmer" turnUp
          working # action @"Cooler" turnDown
        capture @"Heating changed" ) # stepped
  # looped # with mildEvening # closed
