module FreshOnReturn.HTML (freshOnReturn) where

import Prelude (Unit, (#), ($), (>>>))

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import FreshOnReturn (fetchRates, fetchedLine)
import PUI (actedAt, captured, closed, landed, load)
import PUI.Web (cl, pageReady, staticText, text, textAt, windowFocused)
import PUI.Web.HTML (article, h2, indeterminateLinearProgress, mounted, output, p, table, tbody, td, th, tr)
import QualifiedDo.Semigroupoid as Semigroupoid

freshOnReturn :: Effect Unit
freshOnReturn =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> ( article >>> cl "card" $ Semigroupoid.do
    h2 $ staticText "Exchange rates"
    ( Semigroupoid.do
      indeterminateLinearProgress # load fetchRates
      output @"Rates fetched" captured ) # landed
    table $ tbody $
      ( tr $ Semigroupoid.do
        th $ textAt @"pair"
        td $ textAt @"rate" ) # actedAt @"pair" @"rates"
    p >>> cl "caption" $ text fetchedLine )
  # closed
