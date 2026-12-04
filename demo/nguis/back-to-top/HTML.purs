module BackToTop.HTML (backToTop) where

import Prelude (Unit, (#), ($), (>>>))

import BackToTop (feedLine, fetchLatest)
import Effect (Effect)
import PUI (actedAt, captured, closed, landed, load)
import PUI.Web (cl, sentinel, staticText, text, textAt)
import PUI.Web.HTML (article, h2, indeterminateLinearProgress, li, mounted, output, p, span, ul)
import QualifiedDo.Semigroupoid as Semigroupoid

backToTop :: Effect Unit
backToTop =
  mounted $ sentinel >>> ( article >>> cl "card" $ Semigroupoid.do
    h2 $ staticText "Latest orders"
    ( Semigroupoid.do
      indeterminateLinearProgress # load fetchLatest
      output @"Orders fetched" captured ) # landed
    p >>> cl "caption" $ text feedLine
    ul $
      ( li $ Semigroupoid.do
        textAt @"number"
        span $ textAt @"table" ) # actedAt @"number" @"orders" )
  # closed
