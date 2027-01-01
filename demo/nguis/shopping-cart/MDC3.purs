module ShoppingCart.MDC3 (shoppingCart) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, edits, atArrayOf, looped, stepped, with)
import PUI.Web (inCase, text, textAt)
import PUI.Web.MDC3 (body, bodyLarge, button, columnHeader, dataCell, dataRow, dataTable, filledIntegerField, iconButton, indeterminateLinearProgress, pickList)
import QualifiedDo.Semigroupoid as Semigroupoid
import ShoppingCart (addUnit, cartLines, lineStanding, lineTotalLine, morningShelf, removeUnit, returnEverything, setQuantity, shelf, shelfLine, shortLine, totalLine)

shoppingCart :: Effect Unit
shoppingCart =
  body $ Semigroupoid.do
    bodyLarge $ text totalLine
    ( Semigroupoid.do
      AnyOf.do
        pickList @"Unit added" @"name" @"added" shelf $ text shelfLine
        dataTable "Cart"
          ( Semigroupoid.do
            columnHeader "Product"
            columnHeader "Qty"
            columnHeader "Total"
            columnHeader "" )
          ( ( dataRow $ AnyOf.do
            ( Semigroupoid.do
              dataCell $ textAt @"product"
              dataCell $ filledIntegerField @"Qty" @"count" @"invalid"
              dataCell $ Semigroupoid.do
                text lineTotalLine
                text shortLine # inCase @"short" lineStanding ) # edits @"Quantity set"
            dataCell $ iconButton @"Unit removed" "remove" ) # atArrayOf @"product" @"line" cartLines )
        button @"Empty cart"
      OneOf.do
        indeterminateLinearProgress # action @"Unit added" addUnit
        indeterminateLinearProgress # action @"Quantity set" setQuantity
        indeterminateLinearProgress # action @"Unit removed" removeUnit
        indeterminateLinearProgress # action @"Empty cart" returnEverything
      capture @"Cart changed" ) # stepped
  # looped # with morningShelf # closed
