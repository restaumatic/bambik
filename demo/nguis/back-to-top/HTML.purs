module BackToTop.HTML (backToTop) where

import Prelude (Unit, (#), ($), (>>>))

import BackToTop (feedLine, fetchLatest)
import Effect (Effect)
import PUI (focusArrayField, action, capture, closed, feeds)
import PUI.Web (sentinel, staticText, text, textAt)
import PUI.Web.HTML (div, h2, indeterminateLinearProgress, li, mounted, output, p, span, ul)
import QualifiedDo.Semigroupoid as Semigroupoid

backToTop :: Effect Unit
backToTop =
  mounted $ sentinel @"Top reached" div >>> capture @"Top reached" >>> ( div $ Semigroupoid.do
    h2 $ staticText "Latest orders"
    ( Semigroupoid.do
      feeds @"Top reached"
      indeterminateLinearProgress # action @"Top reached" fetchLatest
      output @"Orders fetched" )
    p $ text feedLine
    ul $
      ( li $ Semigroupoid.do
        textAt @"number"
        span $ textAt @"table" ) # focusArrayField @"number" @"orders" )
  # closed
