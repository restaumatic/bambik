module CounterMDC3 (counterMDC3) where

import Prelude ((#), ($), Unit, const)

import CounterViewModel (blankCounter, freshCount, increment, render)
import Data.Variant (match)
import Effect (Effect)
import PUI (modeled, mvu)
import PUI.Web (copy, shown)
import PUI.Web.MDC3 (body, button, headlineLarge)
import QualifiedDo.Semigroupoid as Semigroupoid

counterMDC3 :: Effect Unit
counterMDC3 =
  body $
    ( Semigroupoid.do
      headlineLarge (copy @"countLine") # shown
      button @"Count" {} # modeled (match { "Count": const increment }) render freshCount
    ) # mvu blankCounter
