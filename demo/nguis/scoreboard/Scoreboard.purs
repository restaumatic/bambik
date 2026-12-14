module Scoreboard (Board, Score, Tick, clockPeriod, emptyBoard, goalScored, scoreLine, summaryLine) where

import Prelude (map, mod, otherwise, pure, show, ($), (*), (+), (<>), (==))

import Effect.Aff (Aff)

import Data.Array (any, filter, index, length, range, snoc)
import Data.Foldable (maximumBy)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord (comparing)

type Score = { points :: Int, team :: String }

type Board = { scores :: Array Score }

type Tick = { scores :: Array Score, time :: { hours :: Int, minutes :: Int, seconds :: Int } }

clockPeriod :: { ms :: Number }
clockPeriod = { ms: 1000.0 }

emptyBoard :: Board
emptyBoard = { scores: [] }

goalScored :: Tick -> Aff [ "Goal scored" :: Board ]
goalScored { time, scores } = pure $ ."Goal scored" $ { scores: recorded (goalAt (time.minutes * 60 + time.seconds)) scores }

scoreLine :: Score -> String
scoreLine { team, points } = team <> ": " <> show points

summaryLine :: Board -> String
summaryLine { scores } =
  show count <> (if count == 1 then " team" else " teams") <> " on the board — leading: " <> leaderLine scores
  where
  count = length scores

leaderLine :: Array Score -> String
leaderLine scores = case maximumBy (comparing _.points) scores of
  Just { team, points } -> team <> " (" <> show points <> ")"
  Nothing -> "—"

goalAt :: Int -> Score
goalAt beat = { team: pick teams beat, points: scored (pick teams beat) beat }

recorded :: Score -> Array Score -> Array Score
recorded score scores
  | any (\known -> known.team == score.team) scores = map (\known -> if known.team == score.team then score else known) scores
  | otherwise = snoc scores score

scored :: String -> Int -> Int
scored team beat = length (filter (\i -> pick teams i == team) (range 0 beat))

pick :: Array String -> Int -> String
pick options i = fromMaybe "" (index options (i `mod` length options))

teams :: Array String
teams = [ "Owls", "Foxes", "Herons" ]
