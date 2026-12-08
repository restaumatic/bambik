module BackToTop (Feed, Order, fetchLatest, feedLine) where

import Prelude (bind, discard, map, mod, pure, show, (*), (+), (-), (/), (<$>), (<>))

import Data.Array (range)
import Data.DateTime.Instant (unInstant)
import Data.Int as Int
import Data.Number as Number
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)
import Effect.Now (now)

type Feed = { latest :: Int, orders :: Array Order }

type Order = { number :: String, table :: String }

fetchLatest :: {} -> Aff [ "Orders fetched" :: Feed ]
fetchLatest _ = do
  delay (Milliseconds 300.0)
  latest <- liftEffect latestOrder
  pure (."Orders fetched" { latest, orders: map order (range latest (latest - 29)) })

feedLine :: Feed -> String
feedLine { latest } = "The newest is order " <> show latest <> "."

-- an order every half second since midnight UTC
latestOrder :: Effect Int
latestOrder = do
  Milliseconds sinceEpoch <- unInstant <$> now
  pure (1000 + Int.floor ((sinceEpoch - Number.floor (sinceEpoch / day) * day) / 500.0))
  where
  day = 86400000.0

order :: Int -> Order
order n = { number: "Order " <> show n, table: "table " <> show (mod (n * 7) 42 + 1) }
