module TipCalculatorMDC2 (tipCalculatorMDC2) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Effect (Effect)
import PUI (projection, mvu, derived)
import PUI.Web.HTML (rangeInput, shown, body, staticText, text)
import PUI.Web.MDC2 (body2, card, elevation20, filledTextField, slider)
import QualifiedDo.Category as Category
import TipCalculatorLogic (dinnerBill, perPersonText, tipAmountText, totalText, whole)

tipCalculatorMDC2 :: Effect Unit
tipCalculatorMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          filledTextField @"Bill amount" {}
          slider @"Tip percentage" {}
          rangeInput @"Tip percentage"
          ( body2 $ RecordToRecord.do
              staticText "Tip: "
              text @"Tip percentage" # projection whole
              staticText "%" ) # shown
          ( body2 $ RecordToRecord.do
              staticText "Split between: "
              text @"Split between" # projection whole
              staticText " people" ) # shown
          slider @"Split between" {}
          ( body2 $ RecordToRecord.do
              staticText "Tip amount: "
              text @"tipAmount" ) # shown # derived { tipAmount: tipAmountText }
          ( body2 $ RecordToRecord.do
              staticText "Total: "
              text @"total" ) # shown # derived { total: totalText }
          ( body2 $ RecordToRecord.do
              staticText "Per person: "
              text @"perPerson" ) # shown # derived { perPerson: perPersonText }
      ) # mvu dinnerBill
