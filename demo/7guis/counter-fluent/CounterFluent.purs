module CounterFluent (counterFluent) where

import Prelude ((#), ($), Unit)

import CounterViewModel (countLine, freshCount, increment)
import Effect (Effect)
import PUI (folded, into, looping, stepping)
import PUI.Web.Fluent (body, button, title3)
import PUI.Web (copy, shown)
import QualifiedDo.Semigroupoid as Semigroupoid

counterFluent :: Effect Unit
counterFluent =
  body $
    ( Semigroupoid.do
      folded freshCount
      countLine # into @"countLine"
      title3 (copy @"countLine") # shown
      button @"Count" {}
      increment # stepping @"Count"
    ) # looping
