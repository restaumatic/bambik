module ProductReviewShoelace (productReviewShoelace) where

import Prelude (Unit, ($), (#), (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant.Case (caseText)
import Effect (Effect)
import ProductReviewLogic (freshImpression, headlineQuote, recommendNote, starGlyphs, submittedLine)
import PUI (forCase, mvu, projection, required)
import PUI.Web (choice)
import PUI.Web.HTML (shown, body, p, staticText, text)
import PUI.Web.Shoelace (button, card, divider, rating, select, textArea, textField, toast, toggleSwitch)
import QualifiedDo.Category as Category

productReviewShoelace :: Effect Unit
productReviewShoelace =
  body $
    card $ Category.do
      ( Category.do
          rating @"Overall rating" {}
          textField @"Headline" {}
          textArea @"Your review" { rows: 4 }
          select @"How long have you owned it?" {}
            [ choice @"less than a month", choice @"1–12 months", choice @"more than a year" ] # required
          toggleSwitch @"I'd recommend it to a friend" {}
          textField @"Nickname" {}
          divider # shown
      ) # mvu freshImpression
      ( p $ RecordToRecord.do
          staticText "Preview: "
          text @"Overall rating" (starGlyphs <<< _."Overall rating")
          text @"Headline" (headlineQuote <<< _."Headline")
          staticText " · owned "
          text @"How long have you owned it?" (caseText <<< _."How long have you owned it?")
          text @"I'd recommend it to a friend" (recommendNote <<< _."I'd recommend it to a friend") ) # shown
      button @"Submit review" {}
      toast # forCase @"Submit review" submittedLine
