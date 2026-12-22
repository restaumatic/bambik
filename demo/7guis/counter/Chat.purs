module Counter.Chat (counter) where

import Prelude ((#), ($))

import Counter (countLine, freshCount, increment)
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Chat (Session, body, button, heading, text, working)
import QualifiedDo.Semigroupoid as Semigroupoid

counter :: Effect Session
counter =
  body $ Semigroupoid.do
    heading $ text countLine
    ( Semigroupoid.do
      button @"Count"
      working # action @"Count" increment
      capture @"Counted" ) # stepped
  # looped # with freshCount # closed
