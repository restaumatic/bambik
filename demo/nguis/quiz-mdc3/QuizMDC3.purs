module QuizMDC3 (quizMDC3) where

import Prelude ((#), ($), Unit, const, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (forProperty, muted, mvu, projection, toCase, updated)
import PUI.Web.HTML (shown, body, provided, staticText, text, textAs)
import PUI.Web.MDC3 (bodyLarge, button, card, elevation5, headlineMedium, headlineSmall, linearProgress, listOf)
import QualifiedDo.Category as Category
import QuizLogic (answer, finalScoreLine, freshQuizRun, progressFraction, progressLine, quizPhase)

quizMDC3 :: Effect Unit
quizMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          ( RecordToRecord.do
              linearProgress @"question" # projection progressFraction
              bodyLarge RecordToRecord.do
                textAs @"progress" progressLine ) # muted
          ( Category.do
              headlineMedium (text @"prompt") # shown
              listOf {} _.choices (text @"label") # toCase @"picked" _.key ) # provided @"asking" quizPhase # updated (match { picked: answer })
          ( Category.do
              ( headlineSmall $ RecordToRecord.do
                  textAs @"finalScore" finalScoreLine )
              button @"Restart" { icon: "replay" } ) # provided @"finished" quizPhase # updated (match { "Restart": const (const freshQuizRun) })
      ) # mvu freshQuizRun
