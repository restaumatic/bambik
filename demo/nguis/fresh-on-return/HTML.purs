module FreshOnReturn.HTML (freshOnReturn) where

import Prelude (Unit, (#), ($), (>>>))

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import FreshOnReturn (fetchRates)
import PUI (actedAt, captured, closed, landed, load)
import PUI.Web (pageReady, pageShown, staticText, textAt)
import PUI.Web.HTML (div, h2, indeterminateLinearProgress, mounted, output, table, tbody, td, th, tr)
import QualifiedDo.Semigroupoid as Semigroupoid

freshOnReturn :: Effect Unit
freshOnReturn =
  mounted $ VariantToRecord.do
    pageReady
    pageShown
  >>> ( div $ Semigroupoid.do
    h2 $ staticText "Exchange rates"
    ( Semigroupoid.do
      indeterminateLinearProgress # load fetchRates
      output @"Rates fetched" captured ) # landed
    table $ tbody $
      ( tr $ Semigroupoid.do
        th $ textAt @"pair"
        td $ textAt @"rate" ) # actedAt @"pair" @"rates" )
  # closed
