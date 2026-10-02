module CounterHTML (counterHTML) where

import Prelude ((#), ($), Unit)

import CounterViewModel (countLine, freshCount, increment)
import Effect (Effect)
import PUI (folded, into, looping, stepping)
import PUI.Web (copy, shown)
import PUI.Web.HTML (body, button, div, h4)
import QualifiedDo.Semigroupoid as Semigroupoid

counterHTML :: Effect Unit
counterHTML =
  body $ div $ ( Semigroupoid.do
    folded freshCount
    countLine # into @"countLine"
    h4 (copy @"countLine") # shown
    button @"Count" {}
    increment # stepping @"Count"
  ) # looping
