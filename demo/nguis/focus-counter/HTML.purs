module FocusCounter.HTML (focusCounter) where

import Prelude (Unit, (#), ($), (>>>))

import Effect (Effect)
import FocusCounter (countLine, freshCount, increment)
import PUI (closed, fold, looped, stepped, with)
import PUI.Web (text, windowFocused)
import PUI.Web.HTML (button, h2, mounted)
import QualifiedDo.Semigroupoid as Semigroupoid

focusCounter :: Effect Unit
focusCounter =
  mounted $ windowFocused >>> ( Semigroupoid.do
    h2 $ text countLine
    ( Semigroupoid.do
      button @"Count"
      fold @"Count" increment ) # stepped
  # looped # with freshCount # closed )
