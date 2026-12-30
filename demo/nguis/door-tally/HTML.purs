module DoorTally.HTML (doorTally) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import DoorTally (adultIn, adultOut, childIn, childOut, noAdults, noChildren, passed, tallyLine)
import Effect (Effect)
import PUI (action, closed, fold, folded)
import PUI.Web (text)
import PUI.Web.HTML (body, button, div, h4, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid

doorTally :: Effect Unit
doorTally =
  body $ div $ ( Semigroupoid.do
    h4 $ text tallyLine
    AnyOf.do
      button @"Adult in"
      button @"Adult out"
      button @"Child in"
      button @"Child out"
    OneOf.do
      indeterminateLinearProgress # action @"Adult in" adultIn
      indeterminateLinearProgress # action @"Adult out" adultOut
      indeterminateLinearProgress # action @"Child in" childIn
      indeterminateLinearProgress # action @"Child out" childOut )
  # folded ( EachOf.do
      fold @"adults" @"Adults passed" noAdults passed
      fold @"children" @"Children passed" noChildren passed )
  # closed
