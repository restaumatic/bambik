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
          ( bodyMedium $ RecordToRecord.do
              staticChrome "Tip: "
              textAs @"tipPercentageText" tipPercentageText
              staticChrome "%" ) # shown
          ( bodyMedium $ RecordToRecord.do
              staticChrome "Split between: "
              textAs @"splitBetweenText" splitBetweenText
              staticChrome " people" ) # shown
          slider @"Split between" {}
          ( bodyMedium $ RecordToRecord.do
              staticChrome "Tip amount: "
              textAs @"tipAmount" tipAmountText )
          ( bodyMedium $ RecordToRecord.do
              staticChrome "Total: "
              textAs @"total" totalText )
          ( bodyMedium $ RecordToRecord.do
              staticChrome "Per person: "
              textAs @"perPerson" perPersonText )
      ) # mvu dinnerBill
