module QuizMDC3 (quizMDC3) where

import Prelude ((#), ($), Unit, const, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (forProperty, mvu, projection, toCase, updated)
import PUI.Web.HTML (shown, body, provided, staticText, text)
import PUI.Web.MDC3 (bodyLarge, button, card, elevation5, headlineMedium, headlineSmall, linearProgress, listOf)
import QualifiedDo.Category as Category
import QuizLogic (answer, freshQuizRun, progressFraction, questionCountText, questionNumberText, quizPhase)

quizMDC3 :: Effect Unit
quizMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          ( RecordToRecord.do
              linearProgress @"question" # projection progressFraction
              bodyLarge RecordToRecord.do
                staticText "Question "
                text (questionNumberText <<< _.question)
                staticText " of "
                staticText questionCountText
                staticText " · Score "
                text (show <<< _.correct) ) # shown
          ( Category.do
              headlineMedium (text _.prompt) # shown
              listOf {} _.choices (text _.label) # toCase @"picked" _.key ) # provided @"asking" quizPhase # updated (match { picked: answer })
          ( Category.do
              ( headlineSmall $ RecordToRecord.do
                  staticText "Final score: "
                  text (show <<< _.correct)
                  staticText " / "
                  text (show <<< _.total) ) # shown
              button @"Restart" { icon: "replay" } ) # provided @"finished" quizPhase # updated (match { "Restart": const (const freshQuizRun) })
      ) # mvu freshQuizRun
