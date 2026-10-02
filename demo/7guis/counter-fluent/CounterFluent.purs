module CounterFluent (counterFluent) where

import Prelude ((#), ($), Unit, const)

import CounterViewModel (blankCounter, freshCount, increment, render)
import Data.Variant (match)
import Effect (Effect)
import PUI (modeled, mvu)
import PUI.Web.Fluent (body, button, title3)
import PUI.Web (copy, shown)
import QualifiedDo.Semigroupoid as Semigroupoid

counterFluent :: Effect Unit
counterFluent =
  body $
    ( Semigroupoid.do
      title3 (copy @"countLine") # shown
      button @"Count" {} # modeled (match { "Count": const increment }) render freshCount
    ) # mvu blankCounter
