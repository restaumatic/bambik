module FocusOrReady (Time, glancePeriod, whenLine) where

import Prelude ((<), (<>), show)

type Time = { hours :: Int, minutes :: Int, seconds :: Int }

glancePeriod :: { ms :: Number }
glancePeriod = { ms: 3600000.0 }

whenLine :: { time :: Time, zone :: String } -> String
whenLine { time, zone } = "It is " <> padded time.hours <> ":" <> padded time.minutes <> ":" <> padded time.seconds <> " in " <> zone <> "."

padded :: Int -> String
padded n = if n < 10 then "0" <> show n else show n
