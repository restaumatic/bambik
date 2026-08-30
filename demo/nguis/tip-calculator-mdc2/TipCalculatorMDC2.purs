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
          ( body2 $ Category.do
              staticText "Tip: "
              textAs @"tipPercentageText" tipPercentageText
              staticText "%" ) # shown
          ( body2 $ Category.do
              staticText "Split between: "
              textAs @"splitBetweenText" splitBetweenText
              staticText " people" ) # shown
          slider @"Split between" {}
          ( body2 $ Category.do
              staticText "Tip amount: "
              textAs @"tipAmount" tipAmountText )
          ( body2 $ Category.do
              staticText "Total: "
              textAs @"total" totalText )
          ( body2 $ Category.do
              staticText "Per person: "
              textAs @"perPerson" perPersonText )
      ) # mvu dinnerBill
