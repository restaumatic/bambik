module Quiz.MDC3 (quiz) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (provided, text, textAt)
import PUI.Web.MDC3 (body, bodyLarge, button', headlineMedium, headlineSmall, indeterminateLinearProgress, linearProgress, listOf)
import QualifiedDo.Semigroupoid as Semigroupoid
import Quiz (answer, askedPrompt, choices, finalScoreLine, freshQuizRun, questionLine, quizPhase, quizProgress, restartQuiz)

quiz :: Effect Unit
quiz =
  body $ Semigroupoid.do
    linearProgress quizProgress
    ( Semigroupoid.do
      AnyOf.do
        ( Semigroupoid.do
          bodyLarge $ text questionLine
          headlineMedium $ text askedPrompt
          listOf @"Question answered" @"key" @"answered" choices $ textAt @"choice" ) # provided @"asking" quizPhase
        ( Semigroupoid.do
          headlineSmall $ text finalScoreLine
          button' @"Restart" { icon: "replay" } ) # provided @"finished" quizPhase
      OneOf.do
        indeterminateLinearProgress # action @"Question answered" answer
        indeterminateLinearProgress # action @"Restart" restartQuiz
      EachOf.do
        capture @"Answer recorded"
        capture @"Quiz restarted" ) # stepped
  # looped # with freshQuizRun # closed
