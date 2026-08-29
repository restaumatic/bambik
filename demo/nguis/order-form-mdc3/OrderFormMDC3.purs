module OrderFormMDC3 (orderFormMDC3) where

import Prelude (Unit, (#), ($), show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Data.Variant (match)
import Data.Variant.Case (caseText)
import Effect (Effect)
import OrderFormLogic (customerLine, deliveryDistance, distanceOf, estimateDistance, fulfillmentCase, fulfillmentOf, fulfillmentState, kmText, loadOrder, methodName, orderIdsLine, paidLine, printReceipt, receiptLine, rejectionLine, selection, setDistance, staleDistanceForgotten, submitOrder, submittedLine, summarySettleTime)
import PUI (action, armed, atCase, atField, bracketed, debounced, field, forCase, forProperty, looped, muted, projection, required, settled, updated, with)
import PUI.Web (choice)
import PUI.Web.HTML (body, inCase, shown, shownWhen, staticChrome, staticText, text, textAs)
import PUI.Web.MDC3 (bodyLarge, button, card, elevation5, filledTextArea, filledTextField, headlineSmall, indeterminateLinearProgress, segmentedButton, snackbar, tabBar, titleMedium)
import QualifiedDo.Category as Category

orderFormMDC3 :: Effect Unit
orderFormMDC3 =
  body $ ( elevation5 Category.do
      indeterminateLinearProgress @"busy" # action loadOrder
      ( Category.do
          ( headlineSmall $ RecordToRecord.do
              staticChrome "Order "
              text @"Short ID" )
          card $ Category.do
            (titleMedium $ staticText "Identifier") # shown
            filledTextField @"Short ID" {}
            filledTextField @"Unique ID" {}
          card ( Category.do
              (titleMedium $ staticText "Customer") # shown
              ( Category.do
                  filledTextField @"First name" {}
                  filledTextField @"Last name" {} ) # field @"customer" )
          card ( Category.do
              (titleMedium $ staticText "Fulfillment") # shown
              ( ( Category.do
                    tabBar @"selected"
                      [ choice @"Dine in", choice @"Takeaway", choice @"Delivery" ]
                    filledTextField @"Table" {} # inCase @"Dine in" selection
                    filledTextField @"Time" {} # inCase @"Takeaway" selection
                    ( Category.do
                        filledTextField @"Address" {} # settled staleDistanceForgotten
                        ( Category.do
                            button @"Estimate distance" { icon: "near_me" }
                            indeterminateLinearProgress @"busy" # action estimateDistance # atCase @"Estimate distance" ) # updated (match { estimated: setDistance })
                        ( bodyLarge $ RecordToRecord.do
                            staticChrome "Distance "
                            textAs @"kmText" kmText
                            staticChrome " km" ) # forProperty # shownWhen @"estimated" distanceOf ) # inCase @"Delivery" selection ) # bracketed fulfillmentState fulfillmentCase ) # field @"fulfillment" )
          card $ Category.do
            (titleMedium $ staticText "Total") # shown
            filledTextField @"Total" {}
          card ( Category.do
              (titleMedium $ staticText "Payment") # shown
              ( Category.do
                  segmentedButton @"Method"
                    [ choice @"cash", choice @"card" ] # required
                  filledTextField @"Paid" {}
                  ( bodyLarge $ RecordToRecord.do
                      staticChrome "Paying by "
                      textAs @"methodName" methodName ) ) # field @"payment" )
          card $ Category.do
            (titleMedium $ staticText "Remarks") # shown
            filledTextArea @"Remarks" { columns: 80, rows: 3 }
      ) # looped
      bodyLarge ( Category.do
          ( RecordToRecord.do
              textAs @"orderIds" orderIdsLine
              ( RecordToRecord.do
                  textAs @"customer" customerLine ) # atField @"customer"
              staticChrome ", fulfilled as "  ) # shown # debounced summarySettleTime
          ( RecordToRecord.do
              staticChrome "dine in at table "
              text @"Table" ) # shownWhen @"Dine in" fulfillmentOf
          ( RecordToRecord.do
              staticChrome "takeaway at "
              text @"Time" ) # shownWhen @"Takeaway" fulfillmentOf
          ( RecordToRecord.do
              staticChrome "delivery to "
              text @"Address" ) # forProperty # shownWhen @"Delivery" fulfillmentOf
          ( RecordToRecord.do
              staticChrome " ("
              textAs @"kmText" kmText
              staticChrome " km away)" ) # forProperty # shownWhen @"estimated" deliveryDistance
          ( ( RecordToRecord.do
              textAs @"paid" paidLine ) # atField @"payment" ) # debounced summarySettleTime ) # muted
      ( RecordToVariant.do
          button @"Submit order" { icon: "save" }
          button @"Receipt" { icon: "file" } ) # armed
      VariantToVariant.do
        indeterminateLinearProgress @"busy" # action submitOrder # atCase @"Submit order"
        indeterminateLinearProgress @"busy" # action printReceipt # atCase @"Receipt"
      VariantToRecord.do
        snackbar # forCase @"orderSubmitted" submittedLine
        snackbar # forCase @"submissionFailed" rejectionLine
        snackbar # forCase @"receiptPrinted" receiptLine
  ) # with {}
