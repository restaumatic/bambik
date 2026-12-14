module Timer (Moment, Timed, Timer, TimerRow, elapsedFraction, progressLine, rerun, restarted, tenSecondFreshTimer, tickPeriod) where

import Prelude (pure, ($), (*), (+), (-), (/), (<=), (<>), (>=), min, show)

import Effect.Aff (Aff)

import Data.Int (floor, toNumber)

type Timer = { | TimerRow () }

type Timed = { | TimerRow ( time :: Moment ) }

type TimerRow r =
  ( "Duration" ::
      { current :: Number
      , max :: Number
      , min :: Number
      , step :: [ continuous :: {}, discrete :: Number ]
      }
  , run :: { elapsed :: Number, limit :: Number, since :: Moment }
  | r
  )

type Moment = { ms :: Number }

tenSecondFreshTimer :: Timer
tenSecondFreshTimer =
  { "Duration": { current: 10.0, min: 0.0, max: 60.0, step: .discrete 1.0 }
  , run: { elapsed: 0.0, limit: 10.0, since: { ms: 0.0 } }
  }

tickPeriod :: { ms :: Number }
tickPeriod = { ms: 100.0 }

type Done = [ "Duration set" :: Timer, "Timer restarted" :: Timer ]

restarted :: Timed -> Aff Done
restarted { "Duration": duration, time } = pure $ ."Timer restarted" $ { "Duration": duration, run: { elapsed: 0.0, limit: duration.current, since: time } }

rerun :: Timed -> Aff Done
rerun { "Duration": duration, run, time } = pure $ ."Duration set" $
  { "Duration": duration, run: { elapsed: elapsedAt time run, limit: duration.current, since: time } }

elapsedFraction :: Timed -> Number
elapsedFraction { run, time } =
  if run.limit <= 0.0 then 1.0 else min 1.0 (elapsedAt time run / (1000.0 * run.limit))

progressLine :: Timed -> String
progressLine { run, time } = show (toNumber (floor (elapsedAt time run / 100.0)) / 10.0) <> "s / " <> show run.limit <> "s"

elapsedAt :: Moment -> { elapsed :: Number, limit :: Number, since :: Moment } -> Number
elapsedAt moment { elapsed, limit, since } =
  if elapsed >= 1000.0 * limit then elapsed else min (1000.0 * limit) (elapsed + moment.ms - since.ms)
