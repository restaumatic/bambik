module CounterShoelace (counterShoelace) where

import Prelude ((#), ($), Unit, const)

import CounterViewModel (blankCounter, freshCount, increment, render)
import Data.Variant (match)
import Effect (Effect)
import PUI (modeled, mvu)
import PUI.Web (copy, shown)
import PUI.Web.HTML (h4)
import PUI.Web.Shoelace (body, button)
import QualifiedDo.Semigroupoid as Semigroupoid

counterShoelace :: Effect Unit
counterShoelace =
  body $
    ( Semigroupoid.do
      h4 (copy @"countLine") # shown
      button @"Count" {} # modeled (match { "Count": const increment }) render freshCount
    ) # mvu blankCounter
