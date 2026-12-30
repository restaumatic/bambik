module AtAGlance.HTML (atAGlance) where

import Prelude (Unit, (#), ($), (>>>))

import AtAGlance (lookPeriod, timeLine, zoneLine)
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (capture, closed)
import PUI.Web (pageReady, staticText, text, timeZone, timestamped, windowFocused)
import PUI.Web.HTML (div, h2, mounted, p, strong)
import QualifiedDo.Semigroupoid as Semigroupoid

atAGlance :: Effect Unit
atAGlance =
  mounted $ OneOf.do
    pageReady @"Looked at"
    windowFocused @"Looked at"
  >>> capture @"Looked at"
  >>> ( div $ Semigroupoid.do
    h2 $ staticText "At a glance"
    ( p $ strong $ text timeLine ) # timestamped @"time" lookPeriod
    ( p $ text zoneLine ) # timeZone @"zone" )
  # closed
