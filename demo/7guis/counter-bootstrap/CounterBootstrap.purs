module CounterBootstrap (counterBootstrap) where

import Prelude ((#), ($), Unit)

import CounterViewModel (countLine, freshCount, increment)
import Effect (Effect)
import PUI (folded, into, looping, stepping)
import PUI.Web.Bootstrap (body, button)
import PUI.Web (copy, shown)
import PUI.Web.HTML (h4)
import QualifiedDo.Semigroupoid as Semigroupoid

counterBootstrap :: Effect Unit
counterBootstrap =
  body $
    ( Semigroupoid.do
      folded freshCount
      countLine # into @"countLine"
      h4 (copy @"countLine") # shown
      button @"Count" {}
      increment # stepping @"Count"
    ) # looping
