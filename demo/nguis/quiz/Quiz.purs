module Quiz (QuizRun, answer, askedPrompt, choices, finalScoreLine, freshQuizRun, questionLine, quizPhase, quizProgress, restartQuiz) where

import Prelude (pure, show, ($), (+), (/), (<>), (==))

import Effect.Aff (Aff)

import Data.Array (index, length, mapWithIndex)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), maybe)

type QuizRun = { correct :: Int, question :: Int }

freshQuizRun :: QuizRun
freshQuizRun = { question: 0, correct: 0 }

quizProgress :: QuizRun -> Number
quizProgress { question } = toNumber question / toNumber (length questionCatalogue)

questionLine :: QuizRun -> String
questionLine { question, correct } = "Question " <> show (question + 1) <> " of " <> show (length questionCatalogue) <> " · Score " <> show correct

questionCatalogue :: Array { prompt :: String, choices :: Array String, answer :: Int }
questionCatalogue =
  [ { prompt: "What is the capital of Australia?", choices: [ "Sydney", "Canberra", "Melbourne", "Perth" ], answer: 1 }
  , { prompt: "Which planet is known as the Red Planet?", choices: [ "Venus", "Jupiter", "Mars", "Mercury" ], answer: 2 }
  , { prompt: "Who painted the Mona Lisa?", choices: [ "Leonardo da Vinci", "Michelangelo", "Raphael", "Donatello" ], answer: 0 }
  , { prompt: "What is the largest ocean on Earth?", choices: [ "Atlantic", "Indian", "Arctic", "Pacific" ], answer: 3 }
  , { prompt: "How many continents are there?", choices: [ "five", "six", "seven", "eight" ], answer: 2 }
  ]

type Done = [ "Answer recorded" :: QuizRun, "Quiz restarted" :: QuizRun ]

answer
  :: { answered :: { choice :: String, key :: Int }, correct :: Int, question :: Int }
  -> Aff Done
answer { answered: { key: choice }, question, correct } = pure $ ."Answer recorded" $ case index questionCatalogue question of
  Just q -> { question: question + 1, correct: correct + if choice == q.answer then 1 else 0 }
  Nothing -> { question, correct }

quizPhase :: QuizRun -> [ asking :: {}, finished :: {} ]
quizPhase { question } = case index questionCatalogue question of
  Just _ -> .asking {}
  Nothing -> .finished {}

askedPrompt :: QuizRun -> String
askedPrompt { question } = maybe "" _.prompt (index questionCatalogue question)

choices :: QuizRun -> Array { choice :: String, key :: Int }
choices { question } = maybe [] (\q -> mapWithIndex (\i choice -> { key: i, choice }) q.choices) (index questionCatalogue question)

finalScoreLine :: QuizRun -> String
finalScoreLine { correct } = "Final score: " <> show correct <> " / " <> show (length questionCatalogue)

restartQuiz :: QuizRun -> Aff Done
restartQuiz _ = pure $ ."Quiz restarted" freshQuizRun
