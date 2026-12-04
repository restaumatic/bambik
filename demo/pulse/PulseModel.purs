module PulseModel (Page, Visit, blankName, glancePeriod, greetLine, nextPage, pageLine, visit, visitLine) where

import Prelude (bind, discard, map, pure, show, (*), (+), (-), (<>))

import Data.Array (range)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)

type Visit = { "Note" :: String, visit :: Int }

type Page = { page :: Int, rows :: Array { title :: String } }

-- an hour: the time is read when the chain is fed and never between
glancePeriod :: { ms :: Number }
glancePeriod = { ms: 3600000.0 }

blankName :: {} -> String
blankName _ = ""

greetLine :: { "Name" :: String } -> String
greetLine r = "Hello, " <> r."Name"

visit :: {} -> Aff [ "Visited" :: Visit ]
visit _ = do
  delay (Milliseconds 50.0)
  n <- liftEffect nextVisit
  pure (."Visited" { "Note": "", visit: n })

visitLine :: Visit -> String
visitLine v = "Visit " <> show v.visit

nextPage :: {} -> Aff [ "Page fetched" :: Page ]
nextPage _ = do
  delay (Milliseconds 50.0)
  n <- liftEffect nextVisit
  pure (."Page fetched" { page: n, rows: map (\i -> { title: "Row " <> show i }) (range ((n - 1) * 40 + 1) (n * 40)) })

pageLine :: Page -> String
pageLine p = "Page " <> show p.page

foreign import nextVisit :: Effect Int
