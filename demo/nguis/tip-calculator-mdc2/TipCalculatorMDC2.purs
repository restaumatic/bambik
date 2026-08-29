module TipCalculatorMDC2 (tipCalculatorMDC2) where

import Prelude ((#), ($), Unit, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Effect (Effect)
import PUI (projection, mvu, projected)
import PUI.Web.HTML (body, rangeInput, shown, staticChrome, staticText, text, textAs)
import PUI.Web.MDC2 (body2, card, elevation20, filledTextField, slider)
import QualifiedDo.Category as Category
import TipCalculatorLogic (dinnerBill, perPersonText, splitBetweenText, tipAmountText, tipPercentageText, totalText, whole)

tipCalculatorMDC2 :: Effect Unit
tipCalculatorMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          filledTextField @"Bill amount" {}
          slider @"Tip percentage" {}
          rangeInput @"Tip percentage"
          ( body2 $ RecordToRecord.do
              staticChrome "Tip: "
              textAs @"tipPercentageText" tipPercentageText
              staticChrome "%" ) # shown
          ( body2 $ RecordToRecord.do
              staticChrome "Split between: "
              textAs @"splitBetweenText" splitBetweenText
              staticChrome " people" ) # shown
          slider @"Split between" {}
          ( body2 $ RecordToRecord.do
              staticChrome "Tip amount: "
              textAs @"tipAmount" tipAmountText )
          ( body2 $ RecordToRecord.do
              staticChrome "Total: "
              textAs @"total" totalText )
          ( body2 $ RecordToRecord.do
              staticChrome "Per person: "
              textAs @"perPerson" perPersonText )
      ) # mvu dinnerBill
