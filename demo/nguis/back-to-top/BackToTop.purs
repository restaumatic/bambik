module BackToTop (Feed, Order, fetchLatest, feedLine) where

import Prelude (bind, discard, map, mod, pure, show, (*), (+), (-), (<>))

import Data.Array (range)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)

type Feed = { latest :: Int, orders :: Array Order }

type Order = { number :: String, table :: String }

fetchLatest :: {} -> Aff [ "Orders fetched" :: Feed ]
fetchLatest _ = do
  delay (Milliseconds 300.0)
  new <- liftEffect (randomInt 2 6)
  latest <- liftEffect (arrive new)
  pure (."Orders fetched" { latest, orders: map order (range latest (latest - 29)) })

feedLine :: Feed -> String
feedLine { latest } = "The newest is order " <> show latest <> "."

order :: Int -> Order
order n = { number: "Order " <> show n, table: "table " <> show (mod (n * 7) 42 + 1) }

foreign import arrive :: Int -> Effect Int
