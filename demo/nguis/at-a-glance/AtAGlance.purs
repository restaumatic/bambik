module AtAGlance (Time, dateLine, lookPeriod, timeLine) where

import Prelude ((<), (<>), show)

type Time = { hours :: Int, minutes :: Int, seconds :: Int }

lookPeriod :: { ms :: Number }
lookPeriod = { ms: 3600000.0 }

timeLine :: { time :: Time } -> String
timeLine { time } = padded time.hours <> ":" <> padded time.minutes <> ":" <> padded time.seconds

dateLine :: { zone :: String } -> String
dateLine { zone } = "in " <> zone <> ", when you last looked"

padded :: Int -> String
padded n = if n < 10 then "0" <> show n else show n
