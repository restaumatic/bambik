module Quiz.MDC2 (quiz) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (provided, text, textAt)
import PUI.Web.MDC2 (body, body1, button', headline5, headline6, indeterminateLinearProgress, linearProgress, listOf)
import QualifiedDo.Semigroupoid as Semigroupoid
import Quiz (answer, askedPrompt, choices, finalScoreLine, freshQuizRun, questionLine, quizPhase, quizProgress, restartQuiz)

quiz :: Effect Unit
quiz =
  body $ Semigroupoid.do
    linearProgress quizProgress
    ( Semigroupoid.do
      AnyOf.do
        ( Semigroupoid.do
          body1 $ text questionLine
          headline5 $ text askedPrompt
          listOf @"Question answered" @"key" @"answered" choices $ textAt @"choice" ) # provided @"asking" quizPhase
        ( Semigroupoid.do
          headline6 $ text finalScoreLine
          button' @"Restart" { icon: "replay" } ) # provided @"finished" quizPhase
      OneOf.do
        indeterminateLinearProgress # action @"Question answered" answer
        indeterminateLinearProgress # action @"Restart" restartQuiz
      EachOf.do
        capture @"Answer recorded"
        capture @"Quiz restarted" ) # stepped
  # looped # with freshQuizRun # closed
