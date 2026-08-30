module ShoppingCartMDC3 (shoppingCartMDC3) where

import Prelude (Unit, const, (#), ($), (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (foreach, muted, mvu, projection, toCase, updated, with)
import PUI.Web.HTML (body, clicked, shown, staticChrome, staticText, text, textAs)
import PUI.Web.MDC3 (bodyLarge, button, card, dataCell, dataRow, dataTable, elevation5, listOf)
import QualifiedDo.Category as Category
import ShoppingCartLogic (addUnit, cartLines, catalogueLine, emptyCart, grandTotalText, orderTotalText, productCatalogue, removeUnit)

shoppingCartMDC3 :: Effect Unit
shoppingCartMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          listOf {} productCatalogue ( RecordToRecord.do
              textAs @"product" catalogueLine ) # toCase @"productPicked" { product: _ } # updated (match { productPicked: addUnit }) # shown
          dataTable { label: "Cart", columns: [ "Product", "Qty", "Total" ] }
            ( ( clicked $ dataRow RecordToRecord.do
                  dataCell (text @"product")
                  dataCell (text @"quantity")
                  dataCell ( RecordToRecord.do
                      staticChrome "$"
                      text @"lineTotal" )) # foreach @"product" cartLines ) # toCase @"linePicked" _.product # updated (match { linePicked: removeUnit })
          ( bodyLarge $ RecordToRecord.do
              staticChrome "Total: $"
              textAs @"orderTotalText" orderTotalText ) # shown
          button @"Empty cart" {} # with emptyCart # updated (match { "Empty cart": const })
      ) # mvu emptyCart
