module CounterShoelace (counterShoelace) where

import Prelude ((#), ($), Unit)

import CounterViewModel (countLine, freshCount, increment)
import Effect (Effect)
import PUI (folded, into, looping, stepping)
import PUI.Web (copy, shown)
import PUI.Web.HTML (h4)
import PUI.Web.Shoelace (body, button)
import QualifiedDo.Semigroupoid as Semigroupoid

counterShoelace :: Effect Unit
counterShoelace =
  body $
    ( Semigroupoid.do
      folded freshCount
      countLine # into @"countLine"
      h4 (copy @"countLine") # shown
      button @"Count" {}
      increment # stepping @"Count"
    ) # looping
