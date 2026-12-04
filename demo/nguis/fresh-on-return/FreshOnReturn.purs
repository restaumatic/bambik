module FreshOnReturn (Board, Quote, fetchRates, fetchedLine) where

import Prelude (bind, discard, negate, pure, show, (*), (+), (/), (<>), (==))

import Data.Int (toNumber)
import Data.Number.Format (fixed, toStringWith)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)

type Board = { fetches :: Int, rates :: Array Quote }

type Quote = { pair :: String, rate :: String }

fetchRates :: {} -> Aff [ "Rates fetched" :: Board ]
fetchRates _ = do
  delay (Milliseconds 400.0)
  fetches <- liftEffect countFetch
  rates <- liftEffect (traverse quoted market)
  pure (."Rates fetched" { fetches, rates })

fetchedLine :: Board -> String
fetchedLine { fetches } = if fetches == 1 then "Fetched once, when the page opened." else "Fetched " <> show fetches <> " times: once at the start, then each time you came back."

market :: Array { mid :: Number, pair :: String }
market =
  [ { pair: "EUR / PLN", mid: 4.2710 }
  , { pair: "USD / PLN", mid: 3.6480 }
  , { pair: "GBP / PLN", mid: 4.9120 }
  , { pair: "CHF / PLN", mid: 4.5630 }
  ]

quoted :: { mid :: Number, pair :: String } -> Effect Quote
quoted { mid, pair } = do
  drift <- randomInt (-400) 400
  pure { pair, rate: toStringWith (fixed 4) (mid * (1.0 + toNumber drift / 100000.0)) }

foreign import countFetch :: Effect Int
