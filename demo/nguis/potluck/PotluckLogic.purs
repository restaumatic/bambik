module PotluckLogic (guestCount, guestCountText, guestDish, invitation) where

import Prelude (show, (<>))

import Data.Array (length)
import Data.Variant.Case (caseText)
import Data.Maybe (Maybe(..), maybe)

invitation :: { guests :: Array { name :: String, "Dish" :: Maybe [ "Salad" :: {}, "Lasagna" :: {}, "Pavlova" :: {} ] } }
invitation =
  { guests:
      [ { name: "Ada", "Dish": Nothing }
      , { name: "Grace", "Dish": Nothing }
      , { name: "Edsger", "Dish": Nothing }
      , { name: "Barbara", "Dish": Nothing }
      ]
  }

guestCount :: Array { name :: String, "Dish" :: Maybe [ "Salad" :: {}, "Lasagna" :: {}, "Pavlova" :: {} ] } -> String
guestCount guests = show (length guests)

guestDish :: { name :: String, "Dish" :: Maybe [ "Salad" :: {}, "Lasagna" :: {}, "Pavlova" :: {} ] } -> String
guestDish { name, "Dish": dish } = name <> "’s " <> maybe "" caseText dish <> ", "

guestCountText :: { guests :: Array { name :: String, "Dish" :: Maybe [ "Salad" :: {}, "Lasagna" :: {}, "Pavlova" :: {} ] } } -> String
guestCountText r = guestCount r.guests
