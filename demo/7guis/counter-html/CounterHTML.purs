module CounterHTML (counterHTML) where

import Prelude ((#), ($), Unit, const)

import CounterViewModel (blankCounter, freshCount, increment, render)
import Data.Variant (match)
import Effect (Effect)
import PUI (modeled, mvu)
import PUI.Web (copy, shown)
import PUI.Web.HTML (body, button, div, h4)
import QualifiedDo.Semigroupoid as Semigroupoid

counterHTML :: Effect Unit
counterHTML =
  body $ div $ ( Semigroupoid.do
    h4 (copy @"countLine") # shown
    button @"Count" {} # modeled (match { "Count": const increment }) render freshCount
  ) # mvu blankCounter
