module CounterMDC3 (counterMDC3) where

import Prelude ((#), ($), Unit)

import CounterViewModel (countLine, freshCount, increment)
import Effect (Effect)
import PUI (folded, into, looping, stepping)
import PUI.Web (copy, shown)
import PUI.Web.MDC3 (body, button, headlineLarge)
import QualifiedDo.Semigroupoid as Semigroupoid

counterMDC3 :: Effect Unit
counterMDC3 =
  body $
    ( Semigroupoid.do
      folded freshCount
      countLine # into @"countLine"
      headlineLarge (copy @"countLine") # shown
      button @"Count" {}
      increment # stepping @"Count"
    ) # looping
