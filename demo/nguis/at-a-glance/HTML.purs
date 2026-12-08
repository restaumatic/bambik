module AtAGlance.HTML (atAGlance) where

import Prelude (Unit, (#), ($), (>>>))

import AtAGlance (lookPeriod, timeLine, zoneLine)
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (closed)
import PUI.Web (pageReady, staticText, text, timeZone, timestamped, windowFocused)
import PUI.Web.HTML (div, h2, mounted, p, strong)
import QualifiedDo.Semigroupoid as Semigroupoid

atAGlance :: Effect Unit
atAGlance =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> ( div $ Semigroupoid.do
    h2 $ staticText "At a glance"
    ( p $ strong $ text timeLine ) # timestamped @"time" lookPeriod
    ( p $ text zoneLine ) # timeZone @"zone" )
  # closed
