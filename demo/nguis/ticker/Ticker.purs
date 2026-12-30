module Ticker (Ticker, closedTicker, fetchQuote, phaseLine, quoteLine, stepAway, tick, tickLine, tickPeriod, watch) where

import Prelude (pure, ($), (<>), (+), (/), (==), bind, discard, show)

import Data.Array (last, length, snoc)
import Data.Int (toNumber)
import Data.Maybe (maybe)
import Data.Number.Format (fixed, toStringWith)
import Data.Variant (match)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)

type Ticker = { phase :: [ away :: {}, watching :: {} ], quotes :: Array Number, ticks :: Int }

closedTicker :: Ticker
closedTicker = { phase: .away {}, quotes: [], ticks: 0 }

tickPeriod :: { ms :: Number }
tickPeriod = { ms: 250.0 }

quoteDelay :: { ms :: Number }
quoteDelay = { ms: 800.0 }

phaseLine :: Ticker -> String
phaseLine { phase } = match
  { away: \_ -> "Away from the desk: the board is parked"
  , watching: \_ -> "Watching the market"
  } phase

tickLine :: Ticker -> String
tickLine { ticks } = counted ticks "tick" "ticks" <> " while watching"

quoteLine :: Ticker -> String
quoteLine { quotes } = counted (length quotes) "quote" "quotes" <> " received" <> maybe "" (\p -> ", last " <> toStringWith (fixed 2) p) (last quotes)

watch :: Ticker -> Aff [ "Ticker changed" :: Ticker ]
watch model = pure $ ."Ticker changed" $ model { phase = .watching {} }

stepAway :: Ticker -> Aff [ "Ticker changed" :: Ticker ]
stepAway model = pure $ ."Ticker changed" $ model { phase = .away {} }

tick :: Ticker -> Aff [ "Ticker changed" :: Ticker ]
tick model = pure $ ."Ticker changed" $ model { ticks = model.ticks + 1 }

fetchQuote :: Ticker -> Aff [ "Quote fetched" :: Ticker ]
fetchQuote model = do
  delay (Milliseconds quoteDelay.ms)
  cents <- liftEffect $ randomInt 9000 11000
  pure $ ."Quote fetched" model { quotes = snoc model.quotes (toNumber cents / 100.0) }

counted :: Int -> String -> String -> String
counted n one many = show n <> " " <> if n == 1 then one else many

