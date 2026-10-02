module CounterMDC2 (counterMDC2) where

import Prelude ((#), ($), Unit)

import CounterViewModel (countLine, freshCount, increment)
import Effect (Effect)
import PUI (folded, into, looping, stepping)
import PUI.Web (copy, shown)
import PUI.Web.MDC2 (body, button, headline4)
import QualifiedDo.Semigroupoid as Semigroupoid

counterMDC2 :: Effect Unit
counterMDC2 =
  body $
    ( Semigroupoid.do
      folded freshCount
      countLine # into @"countLine"
      headline4 (copy @"countLine") # shown
      button @"Count" {}
      increment # stepping @"Count"
    ) # looping
