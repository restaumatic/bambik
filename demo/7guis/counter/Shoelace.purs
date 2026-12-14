module Counter.Shoelace (counter) where

import Prelude ((#), ($), Unit)

import Counter (countLine, freshCount, increment)
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (text)
import PUI.Web.HTML (h4)
import PUI.Web.Shoelace (body, button, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid

counter :: Effect Unit
counter =
  body $ Semigroupoid.do
    h4 $ text countLine
    ( Semigroupoid.do
      button @"Count"
      indeterminateLinearProgress # action @"Count" increment
      capture @"Counted" ) # stepped
  # looped # with freshCount # closed
