module Stopwatch (Lap, Moment, Stopwatch, StopwatchRow, Timed, beginTiming, clearStopwatch, elapsedLine, haltTiming, lapLine, lapRows, recordLap, tickPeriod, zeroedStopwatch) where

import Prelude (pure, ($), (+), (-), (/), (<), (<>), show)

import Effect.Aff (Aff)

import Data.Array (mapWithIndex, snoc)
import Data.Int (floor, quot, rem)
import Data.Variant (match)

type Stopwatch = { | StopwatchRow () }

type Timed = { | StopwatchRow ( time :: Moment ) }

type StopwatchRow r =
  ( laps :: Array Number
  , phase :: [ halted :: { elapsed :: Number }, timing :: { since :: Moment } ]
  | r
  )

type Moment = { ms :: Number }

type Lap = { elapsed :: Number, number :: Int }

zeroedStopwatch :: Stopwatch
zeroedStopwatch = { phase: .halted { elapsed: 0.0 }, laps: [] }

tickPeriod :: { ms :: Number }
tickPeriod = { ms: 100.0 }

elapsedLine :: Timed -> String
elapsedLine { phase, time } = formatTime (elapsedAt time phase)

type Done =
  [ "Timing switched" :: Stopwatch
  , "Lap recorded" :: Stopwatch
  , "Stopwatch cleared" :: Stopwatch
  ]

beginTiming :: Timed -> Aff Done
beginTiming { time, phase, laps } = pure $ ."Timing switched" $ { laps, phase: .timing { since: { ms: time.ms - elapsedAt time phase } } }

haltTiming :: Timed -> Aff Done
haltTiming { time, phase, laps } = pure $ ."Timing switched" $ { laps, phase: .halted { elapsed: elapsedAt time phase } }

recordLap :: Timed -> Aff Done
recordLap { time, phase, laps } = pure $ ."Lap recorded" $ { phase, laps: snoc laps (elapsedAt time phase) }

clearStopwatch :: Stopwatch -> Aff Done
clearStopwatch sw = pure $ ."Stopwatch cleared" $ sw { phase = .halted { elapsed: 0.0 }, laps = [] }

lapRows :: Stopwatch -> Array Lap
lapRows { laps } = mapWithIndex (\i t -> { number: i + 1, elapsed: t }) laps

lapLine :: Lap -> String
lapLine lap = "Lap " <> show lap.number <> " — " <> formatTime lap.elapsed

elapsedAt :: Moment -> [ halted :: { elapsed :: Number }, timing :: { since :: Moment } ] -> Number
elapsedAt moment = match { halted: \{ elapsed } -> elapsed, timing: \{ since } -> moment.ms - since.ms }

formatTime :: Number -> String
formatTime ms =
  pad2 (tenths `quot` 600) <> ":" <> pad2 ((tenths `rem` 600) `quot` 10) <> "." <> show (tenths `rem` 10)
  where
  tenths = floor (ms / 100.0)

pad2 :: Int -> String
pad2 n = if n < 10 then "0" <> show n else show n
