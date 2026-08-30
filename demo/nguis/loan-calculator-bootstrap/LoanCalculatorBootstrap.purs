module LoanCalculatorBootstrap (loanCalculatorBootstrap) where

import Prelude (Unit, ($), (#))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Effect (Effect)
import LoanCalculatorLogic (appliedLine, cityCarLoan, interestShare, monthlyText, rateText, totalInterestText)
import PUI (forCase, muted, mvu, projected, required)
import PUI.Web.Bootstrap (badge, button, card, listGroup, listGroupItem, progress, select, sliderLive, textField, toast, toggleSwitch)
import PUI.Web (choice)
import PUI.Web.HTML (body, div, shown, staticChrome, staticText, text, textAs)
import QualifiedDo.Category as Category

loanCalculatorBootstrap :: Effect Unit
loanCalculatorBootstrap =
  body $
    card $ Category.do
      ( Category.do
          textField @"Applicant" {}
          sliderLive @"Amount (€)" {}
          sliderLive @"Term (years)" {}
          select @"Purpose" {}
            [ choice @"Car", choice @"Home improvement", choice @"Holiday" ] # required
          toggleSwitch @"Payment protection insurance" {}
      ) # mvu cityCarLoan
      ( listGroup $ RecordToRecord.do
          listGroupItem ( RecordToRecord.do
              staticChrome "Monthly payment "
              badge { variant: "primary" } (textAs @"monthly" monthlyText) ) # shown
          listGroupItem ( RecordToRecord.do
              staticChrome "Interest rate "
              textAs @"rate" rateText ) # shown
          listGroupItem ( RecordToRecord.do
              staticChrome "Total interest "
              textAs @"totalInterest" totalInterestText ) ) # shown
      ( ( div $ RecordToRecord.do
          staticChrome "Interest share of total repayment"
          progress @"interestShare" ) # projected interestShare ) # shown
      button @"Apply for this loan" {}
      toast # forCase @"Apply for this loan" appliedLine
