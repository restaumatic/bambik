module FreshOnReturn.HTML (freshOnReturn) where

import Prelude (Unit, (#), ($), (>>>))

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import FreshOnReturn (fetchRates)
import PUI (focusArrayField, action, capture, closed, feeds)
import PUI.Web (pageReady, pageShown, staticText, textAt)
import PUI.Web.HTML (div, h2, indeterminateLinearProgress, mounted, output, table, tbody, td, th, tr)
import QualifiedDo.Semigroupoid as Semigroupoid

freshOnReturn :: Effect Unit
freshOnReturn =
  mounted $ OneOf.do
    pageReady @"Page shown"
    pageShown @"Page shown"
  >>> capture @"Page shown"
  >>> ( div $ Semigroupoid.do
    h2 $ staticText "Exchange rates"
    ( Semigroupoid.do
      feeds @"Page shown"
      indeterminateLinearProgress # action @"Page shown" fetchRates
      output @"Rates fetched" )
    table $ tbody $
      ( tr $ Semigroupoid.do
        th $ textAt @"pair"
        td $ textAt @"rate" ) # focusArrayField @"pair" @"rates" )
  # closed
