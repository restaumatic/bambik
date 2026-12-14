module Counter.MDC2 (counter) where

import Prelude ((#), ($), Unit)

import Counter (countLine, freshCount, increment)
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (text)
import PUI.Web.MDC2 (body, button, headline4, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid

counter :: Effect Unit
counter =
  body $ Semigroupoid.do
    headline4 $ text countLine
    ( Semigroupoid.do
      button @"Count"
      indeterminateLinearProgress # action @"Count" increment
      capture @"Counted" ) # stepped
  # looped # with freshCount # closed
