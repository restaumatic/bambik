module ShoppingCart.MDC3 (shoppingCart) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Effect (Effect)
import PUI (action, capture, closed, gatheredOf, looped, stepped, with)
import PUI.Web (text, textAt)
import PUI.Web.MDC3 (body, bodyLarge, button, columnHeader, dataCell, dataRow, dataTable, iconButton, indeterminateLinearProgress, listOf)
import QualifiedDo.Semigroupoid as Semigroupoid
import ShoppingCart (addUnit, cartLines, lineTotalLine, morningShelf, quantityLine, removeUnit, returnEverything, shelf, shelfLine, totalLine)

shoppingCart :: Effect Unit
shoppingCart =
  body $ Semigroupoid.do
    bodyLarge $ text totalLine
    ( Semigroupoid.do
      Interaction.do
        listOf @"Unit added" @"name" @"added" shelf $ text shelfLine
        dataTable "Cart"
          ( Semigroupoid.do
            columnHeader "Product"
            columnHeader "Qty"
            columnHeader "Total"
            columnHeader "" )
          ( ( dataRow $ Semigroupoid.do
            dataCell $ textAt @"product"
            dataCell $ text quantityLine
            dataCell $ text lineTotalLine
            dataCell $ iconButton @"Unit removed" "remove" ) # gatheredOf @"product" @"removed" cartLines )
        button @"Empty cart"
      Transaction.do
        indeterminateLinearProgress # action @"Unit added" addUnit
        indeterminateLinearProgress # action @"Unit removed" removeUnit
        indeterminateLinearProgress # action @"Empty cart" returnEverything
      capture @"Cart changed" ) # stepped
  # looped # with morningShelf # closed
