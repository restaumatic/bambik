module FocusNow.HTML (focusNow) where

import Prelude (Unit, (#), ($), (>>>))

import Effect (Effect)
import FocusNow (glancePeriod, whenLine)
import PUI (closed)
import PUI.Web (text, timeZone, timestamped, windowFocused)
import PUI.Web.HTML (mounted, p)

focusNow :: Effect Unit
focusNow =
  mounted $ windowFocused >>> ( ( p $ text whenLine ) # timeZone @"zone" # timestamped @"time" glancePeriod )
  # closed
