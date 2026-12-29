module Scoreboard (Board, Score, Tick, clockPeriod, goalScored, scoreLine, summaryLine) where

import Prelude (mod, pure, show, ($), (*), (+), (<>), (==))

import Effect.Aff (Aff)

import Data.Array (filter, index, length, range)
import Data.Foldable (maximumBy)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord (comparing)

type Score = { points :: Int, team :: String }

type Board = { scores :: Array Score }

type Tick = { time :: { hours :: Int, minutes :: Int, seconds :: Int } }

clockPeriod :: { ms :: Number }
clockPeriod = { ms: 1000.0 }

-- | The team that scores at this time of day, with its points so far.
goalScored :: Tick -> Aff [ "Goal scored" :: Score ]
goalScored { time } = pure $ ."Goal scored" $ goalAt (time.minutes * 60 + time.seconds)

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

scored :: String -> Int -> Int
scored team beat = length (filter (\i -> pick teams i == team) (range 0 beat))

pick :: Array String -> Int -> String
pick options i = fromMaybe "" (index options (i `mod` length options))

teams :: Array String
teams = [ "Owls", "Foxes", "Herons" ]
