module FocusOrReady.HTML (focusOrReady) where

import Prelude (Unit, (#), ($), (>>>))

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import FocusOrReady (glancePeriod, whenLine)
import PUI (closed)
import PUI.Web (pageReady, text, timeZone, timestamped, windowFocused)
import PUI.Web.HTML (mounted, p)

focusOrReady :: Effect Unit
focusOrReady =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> ( ( p $ text whenLine ) # timeZone @"zone" # timestamped @"time" glancePeriod )
  # closed
