module CounterBootstrap (counterBootstrap) where

import Prelude ((#), ($), Unit, const)

import CounterViewModel (blankCounter, freshCount, increment, render)
import Data.Variant (match)
import Effect (Effect)
import PUI (modeled, mvu)
import PUI.Web.Bootstrap (body, button)
import PUI.Web (copy, shown)
import PUI.Web.HTML (h4)
import QualifiedDo.Semigroupoid as Semigroupoid

counterBootstrap :: Effect Unit
counterBootstrap =
  body $
    ( Semigroupoid.do
      h4 (copy @"countLine") # shown
      button @"Count" {} # modeled (match { "Count": const increment }) render freshCount
    ) # mvu blankCounter
