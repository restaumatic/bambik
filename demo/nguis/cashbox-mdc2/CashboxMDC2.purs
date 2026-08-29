module CashboxMDC2 (cashboxMDC2) where

import Prelude (identity, (#), ($), Unit, (<<<))

import CashboxLogic (applyDeposit, applyPayout, applyRefund, courierFee, customerDeposit, euros, openedTill, standardRefund)
import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Data.Variant (match)
import Effect (Effect)
import PUI (atCase, mvu, projection, subChoice, toCase, updated, with)
import PUI.Web.HTML (body, shown, staticChrome, staticText, text)
import PUI.Web.MDC2 (body1, button, card, elevation20, headline6, confirmed)
import QualifiedDo.Category as Category

cashboxMDC2 :: Effect Unit
cashboxMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          ( headline6 $ RecordToRecord.do
              staticChrome "Till balance: €"
              text @"balance" (euros <<< _.balance) ) # shown
          ( Category.do
              RecordToVariant.do
                button @"Refund a customer" { icon: "undo" } # with standardRefund
                button @"Pay the courier" { icon: "local_shipping" } # with courierFee
                button @"Take a deposit" { icon: "savings" } # with customerDeposit
              ( VariantToVariant.do
                  ( confirmed { title: "Refund the customer?", confirm: "Refund" } $ body1 $ RecordToRecord.do
                      staticChrome "Hand €"
                      text @"amount" (euros <<< _.amount)
                      staticChrome " back to the customer." ) # atCase @"Refund a customer" # toCase @"refunded" identity
                  ( confirmed { title: "Pay the courier?", confirm: "Pay" } $ body1 $ RecordToRecord.do
                      staticChrome "Hand €"
                      text @"amount" (euros <<< _.amount)
                      staticChrome " to the courier." ) # atCase @"Pay the courier" # toCase @"paidOut" identity ) # subChoice ) # updated (match { refunded: applyRefund, paidOut: applyPayout, "Take a deposit": applyDeposit })
      ) # mvu openedTill
