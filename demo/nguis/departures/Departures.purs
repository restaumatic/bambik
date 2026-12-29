module Departures (Board, Departure, announce, boardLine, clockPeriod, flightLine, statusLine) where

import Prelude (div, mod, pure, show, ($), (*), (+), (<>), (==))

import Data.Array (filter, index, length)
import Data.Maybe (fromMaybe)
import Effect.Aff (Aff)

type Departure = { code :: String, status :: String }

type Board = { board :: Array Departure }

clockPeriod :: { ms :: Number }
clockPeriod = { ms: 1000.0 }

-- | The flight the tower announces at this time of day, and where it stands.
announce :: { time :: { hours :: Int, minutes :: Int, seconds :: Int } } -> Aff [ "Flight announced" :: Departure ]
announce { time } = pure $ ."Flight announced" $ at (time.minutes * 60 + time.seconds)
  where
  at beat = { code: pick flights beat, status: pick statuses (beat `div` length flights + beat `mod` length flights) }

flightLine :: Departure -> String
flightLine { code, status } = code <> " — " <> status

-- | The flight last announced with a status.
statusLine :: Departure -> String
statusLine { code, status } = "Latest " <> status <> ": " <> code

boardLine :: Board -> String
boardLine { board } = show (length board) <> " flights on the board, " <> show (length (filter (\d -> d.status == "Departed") board)) <> " departed"

pick :: Array String -> Int -> String
pick options i = fromMaybe "" (index options (i `mod` length options))

flights :: Array String
flights = [ "LH 441", "BA 902", "LO 331", "AF 118", "KL 605" ]

statuses :: Array String
statuses = [ "Scheduled", "Check-in", "Boarding", "Departed" ]
