module CounterMDC2 (counterMDC2) where

import Prelude ((#), ($), Unit, const)

import CounterViewModel (blankCounter, freshCount, increment, render)
import Data.Variant (match)
import Effect (Effect)
import PUI (modeled, mvu)
import PUI.Web (copy, shown)
import PUI.Web.MDC2 (body, button, headline4)
import QualifiedDo.Semigroupoid as Semigroupoid

counterMDC2 :: Effect Unit
counterMDC2 =
  body $
    ( Semigroupoid.do
      headline4 (copy @"countLine") # shown
      button @"Count" {} # modeled (match { "Count": const increment }) render freshCount
    ) # mvu blankCounter
