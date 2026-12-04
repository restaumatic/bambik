module FocusLoad.HTML (focusLoad) where

import Prelude (Unit, (#), ($), (>>>))

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import FocusLoad (visit, visitLine)
import PUI (captured, closed, landed, load)
import PUI.Web (pageReady, text, windowFocused)
import PUI.Web.HTML (indeterminateLinearProgress, mounted, output, p)
import QualifiedDo.Semigroupoid as Semigroupoid

focusLoad :: Effect Unit
focusLoad =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> Semigroupoid.do
    ( Semigroupoid.do
      indeterminateLinearProgress # load visit
      output @"Visited" captured ) # landed
    p $ text visitLine
  # closed
