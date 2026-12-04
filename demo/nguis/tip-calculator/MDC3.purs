module TipCalculator.MDC3 (tipCalculator) where

import Prelude ((#), ($), Unit)

import Effect (Effect)
import PUI (closed, looped, with)
import PUI.Web (text)
import PUI.Web.HTML (rangeInput)
import PUI.Web.MDC3 (body, bodyMedium, filledTextField, slider)
import QualifiedDo.Semigroupoid as Semigroupoid
import TipCalculator (dinnerBill, perPersonLine, splitLine, tipAmountLine, tipLine, totalLine)

tipCalculator :: Effect Unit
tipCalculator =
  body $ Semigroupoid.do
    filledTextField @"Bill amount"
    slider @"Tip percentage"
    rangeInput @"Tip percentage"
    bodyMedium $ text tipLine
    slider @"Split between"
    bodyMedium $ text splitLine
    bodyMedium $ text tipAmountLine
    bodyMedium $ text totalLine
    bodyMedium $ text perPersonLine
  # looped # with dinnerBill # closed
