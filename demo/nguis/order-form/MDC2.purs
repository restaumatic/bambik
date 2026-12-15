module OrderForm.MDC2 (orderForm) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import OrderForm (distanceLine, estimateDistance, fulfillmentMode, loadOrder, orderLine, payingLine, printReceipt, staleDistanceForgotten, submitOrder, summaryLine)
import PUI (acknowledged, action, capture, closed, edits, feeds, looped, stepped)
import PUI.Web (inCaseAt, provided, staticText, text)
import PUI.Web.MDC2 (body, body1, button', card, filledTextArea, filledTextField, group, headline6, indeterminateLinearProgress, modal, segment, segmentedButton, snackbar, tab, tabBar)
import QualifiedDo.Semigroupoid as Semigroupoid

orderForm :: Effect Unit
orderForm =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      feeds @"Form opened"
      indeterminateLinearProgress # action @"Form opened" loadOrder
      snackbar @"Order loaded" )
    ( Semigroupoid.do
      headline6 $ text orderLine
      group @"Identifier" $ Semigroupoid.do
        filledTextField @"Short ID"
        filledTextField @"Unique ID"
      group @"Customer" $ Semigroupoid.do
        filledTextField @"First name"
        filledTextField @"Last name"
      group @"Fulfillment" $ Semigroupoid.do
        tabBar @"Mode" $ VariantToVariant.do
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
          ( body1 $ text distanceLine ) # inCaseAt @"estimated" @"distance" ) # inCaseAt @"Delivery" @"Mode"
      group @"Payment" $ Semigroupoid.do
        filledTextField @"Total"
        segmentedButton @"Method" $ VariantToVariant.do
          segment @"Cash"
          segment @"Card"
        filledTextField @"Paid"
        body1 $ text payingLine
      group @"Kitchen" $ filledTextArea @"Remarks" { columns: 80, rows: 3 }
      card $ body1 $ text summaryLine
      ( Semigroupoid.do
        Interaction.do
          button' @"Estimate distance" { icon: "near_me" } # provided @"Delivery" fulfillmentMode
          button' @"Submit order" { icon: "save" }
          button' @"Receipt" { icon: "file" }
        Transaction.do
          indeterminateLinearProgress # action @"Estimate distance" estimateDistance
          indeterminateLinearProgress # action @"Submit order" submitOrder
          indeterminateLinearProgress # action @"Receipt" printReceipt
        ( modal @"Total missing" $ body1 $ staticText "Enter the order's total before submitting it." ) # acknowledged
        Conclusion.do
          capture @"Distance estimated"
          snackbar @"Order submitted"
          snackbar @"Receipt printed" ) # stepped ) # looped # closed
