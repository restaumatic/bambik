module FocusLoadKnot.HTML (focusLoadKnot) where

import Prelude (Unit, (#), ($), (>>>))

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import FocusLoadKnot (visit, visitLine)
import PUI (captured, closed, landed, load, looped)
import PUI.Web (pageReady, text, windowFocused)
import PUI.Web.HTML (indeterminateLinearProgress, input, mounted, output, p)
import QualifiedDo.Semigroupoid as Semigroupoid

focusLoadKnot :: Effect Unit
focusLoadKnot =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> Semigroupoid.do
    ( Semigroupoid.do
      indeterminateLinearProgress # load visit
      output @"Visited" captured ) # landed
    ( Semigroupoid.do
      p $ text visitLine
      input @"Note" "text" ) # looped
  # closed
