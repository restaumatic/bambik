module FocusForm.HTML (focusForm) where

import Prelude (Unit, (#), ($), (>>>))

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import FocusForm (blankName, greetLine)
import PUI (closed, introduced)
import PUI.Web (pageReady, text, windowFocused)
import PUI.Web.HTML (input, mounted, p)
import QualifiedDo.Semigroupoid as Semigroupoid

focusForm :: Effect Unit
focusForm =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> Semigroupoid.do
    input @"Name" "text" # introduced @"Name" blankName
    p $ text greetLine
  # closed
