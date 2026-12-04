module SentinelLoad (Page, nextPage, pageLine) where

import Prelude (bind, discard, map, pure, show, (*), (+), (-), (<>))

import Data.Array (range)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)

type Page = { page :: Int, rows :: Array { title :: String } }

nextPage :: {} -> Aff [ "Page fetched" :: Page ]
nextPage _ = do
  delay (Milliseconds 50.0)
  n <- liftEffect nextVisit
  pure (."Page fetched" { page: n, rows: map (\i -> { title: "Row " <> show i }) (range ((n - 1) * 40 + 1) (n * 40)) })

pageLine :: Page -> String
pageLine p = "Page " <> show p.page

foreign import nextVisit :: Effect Int
