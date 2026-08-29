module QuizMDC2 (quizMDC2) where

import Prelude ((#), ($), Unit, const, show, (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (forProperty, muted, mvu, projection, toCase, updated)
import PUI.Web.HTML (shown, body, provided, staticText, text, textAs)
import PUI.Web.MDC2 (body1, button, card, elevation20, headline5, headline6, linearProgress, listOf)
import QualifiedDo.Category as Category
import QuizLogic (answer, finalScoreLine, freshQuizRun, progressFraction, progressLine, quizPhase)

quizMDC2 :: Effect Unit
quizMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          ( RecordToRecord.do
              linearProgress @"question" # projection progressFraction
              body1 RecordToRecord.do
                textAs @"progress" progressLine ) # muted
          ( Category.do
              headline5 (text @"prompt") # shown
              listOf {} _.choices (text @"label") # toCase @"picked" _.key ) # provided @"asking" quizPhase # updated (match { picked: answer })
          ( Category.do
              ( headline6 $ RecordToRecord.do
                  textAs @"finalScore" finalScoreLine )
              button @"Restart" { icon: "replay" } ) # provided @"finished" quizPhase # updated (match { "Restart": const (const freshQuizRun) })
      ) # mvu freshQuizRun
