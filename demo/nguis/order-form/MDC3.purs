module OrderForm.MDC3 (orderForm) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import OrderForm (distanceLine, estimateDistance, fulfillmentMode, loadOrder, orderLine, payingLine, printReceipt, staleDistanceForgotten, submitOrder, summaryLine)
import PUI (acknowledged, action, capture, closed, edits, feeds, looped, stepped)
import PUI.Web (inCaseAt, provided, staticText, text)
import PUI.Web.MDC3 (body, bodyLarge, button', card, filledTextArea, filledTextField, group, headlineSmall, indeterminateLinearProgress, modal, segment, segmentedButton, snackbar, tab, tabBar)
import QualifiedDo.Semigroupoid as Semigroupoid

orderForm :: Effect Unit
orderForm =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      feeds @"Form opened"
      indeterminateLinearProgress # action @"Form opened" loadOrder
      snackbar @"Order loaded" )
    ( Semigroupoid.do
      headlineSmall $ text orderLine
      group @"Identifier" $ Semigroupoid.do
        filledTextField @"Short ID"
        filledTextField @"Unique ID"
      group @"Customer" $ Semigroupoid.do
        filledTextField @"First name"
        filledTextField @"Last name"
      group @"Fulfillment" $ Semigroupoid.do
        tabBar @"Mode" $ OneOf.do
          tab @"Dine in"
          tab @"Takeaway"
          tab @"Delivery"
        filledTextField @"Table" # inCaseAt @"Dine in" @"Mode"
        filledTextField @"Time" # inCaseAt @"Takeaway" @"Mode"
        ( Semigroupoid.do
          ( Semigroupoid.do
            filledTextField @"Address" # edits @"Address edited"
            indeterminateLinearProgress # action @"Address edited" staleDistanceForgotten
            capture @"Distance forgotten" ) # stepped
          ( bodyLarge $ text distanceLine ) # inCaseAt @"estimated" @"distance" ) # inCaseAt @"Delivery" @"Mode"
      group @"Payment" $ Semigroupoid.do
        filledTextField @"Total"
        segmentedButton @"Method" $ OneOf.do
          segment @"Cash"
          segment @"Card"
        filledTextField @"Paid"
        bodyLarge $ text payingLine
      group @"Kitchen" $ filledTextArea @"Remarks" { columns: 80, rows: 3 }
      card $ bodyLarge $ text summaryLine
      ( Semigroupoid.do
        AnyOf.do
          button' @"Estimate distance" { icon: "near_me" } # provided @"Delivery" fulfillmentMode
          button' @"Submit order" { icon: "save" }
          button' @"Receipt" { icon: "file" }
        OneOf.do
          indeterminateLinearProgress # action @"Estimate distance" estimateDistance
          indeterminateLinearProgress # action @"Submit order" submitOrder
          indeterminateLinearProgress # action @"Receipt" printReceipt
        ( modal @"Total missing" $ bodyLarge $ staticText "Enter the order's total before submitting it." ) # acknowledged
        EachOf.do
          capture @"Distance estimated"
          snackbar @"Order submitted"
          snackbar @"Receipt printed" ) # stepped ) # looped # closed
