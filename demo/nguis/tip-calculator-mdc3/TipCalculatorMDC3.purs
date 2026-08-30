module TipCalculatorMDC3 (tipCalculatorMDC3) where

import Prelude ((#), ($), Unit, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Effect (Effect)
import PUI (projection, mvu, projected)
import PUI.Web.HTML (body, shown, staticChrome, staticText, text, textAs)
import PUI.Web.MDC3 (bodyMedium, card, elevation5, filledTextField, slider)
import QualifiedDo.Category as Category
import TipCalculatorLogic (dinnerBill, perPersonText, splitBetweenText, tipAmountText, tipPercentageText, totalText, whole)

tipCalculatorMDC3 :: Effect Unit
tipCalculatorMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          filledTextField @"Bill amount" {}
          slider @"Tip percentage" {}
          ( bodyMedium $ Category.do
              staticText "Tip: "
              textAs @"tipPercentageText" tipPercentageText
              staticText "%" ) # shown
          ( bodyMedium $ Category.do
              staticText "Split between: "
              textAs @"splitBetweenText" splitBetweenText
              staticText " people" ) # shown
          slider @"Split between" {}
          ( bodyMedium $ Category.do
              staticText "Tip amount: "
              textAs @"tipAmount" tipAmountText )
          ( bodyMedium $ Category.do
              staticText "Total: "
              textAs @"total" totalText )
          ( bodyMedium $ Category.do
              staticText "Per person: "
              textAs @"perPerson" perPersonText )
      ) # mvu dinnerBill
