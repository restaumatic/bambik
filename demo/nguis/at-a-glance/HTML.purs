module AtAGlance.HTML (atAGlance) where

import Prelude (Unit, (#), ($), (>>>))

import AtAGlance (dateLine, lookPeriod, timeLine)
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (closed)
import PUI.Web (cl, pageReady, staticText, text, timeZone, timestamped, windowFocused)
import PUI.Web.HTML (article, h2, mounted, p)
import QualifiedDo.Semigroupoid as Semigroupoid

atAGlance :: Effect Unit
atAGlance =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> ( article >>> cl "card" $ Semigroupoid.do
    h2 $ staticText "At a glance"
    ( p >>> cl "figure" $ text timeLine ) # timestamped @"time" lookPeriod
    ( p >>> cl "caption" $ text dateLine ) # timeZone @"zone" )
  # closed
