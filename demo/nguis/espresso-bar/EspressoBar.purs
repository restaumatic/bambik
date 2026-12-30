module EspressoBar (Drink, Loyalty, Milk, Order, Roast, Size, Sugar, caffeineFraction, cupLine, orderEdited, plainEspresso, placeOrder, theUsual, usualOrder) where

import Prelude (discard, min, otherwise, pure, ($), (*), (+), (-), (<>), (==))

import Data.Number.Format (fixed, toStringWith)
import Data.String (toLower)
import Data.Variant (match, on)
import Data.Variant.Case (caseText)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Type.Proxy (Proxy(..))

type Order =
  { "Decaf" :: Boolean
  , "Drink" :: Drink
  , "Extra shot" :: Boolean
  , "Loyalty member" :: Loyalty
  , "Mark as favorite" :: Boolean
  , "Milk" :: Milk
  , "Roast" :: Roast
  , "Size" :: Size
  , "Sugar" :: Sugar
  , "Takeaway cup" :: Boolean
  , "Name" :: String
  }

type Drink = [ "Espresso" :: {}, "Cappuccino" :: {}, "Latte" :: {} ]

type Size = [ "Small" :: {}, "Medium" :: {}, "Large" :: {} ]

type Milk = [ "Whole milk" :: {}, "Oat milk" :: {}, "Almond milk" :: {}, "No milk" :: {} ]

type Roast = [ "Light" :: {}, "Medium" :: {}, "Dark" :: {} ]

type Sugar =
  { current :: Number
  , min :: Number
  , max :: Number
  , step :: [ discrete :: Number, continuous :: {} ]
  }

type Loyalty = [ member :: {}, guest :: {} ]

usualOrder :: Order
usualOrder =
  { "Name": ""
  , "Drink": ."Cappuccino" {}
  , "Size": ."Medium" {}
  , "Milk": ."Whole milk" {}
  , "Roast": ."Medium" {}
  , "Sugar": sugars 1.0
  , "Extra shot": false
  , "Decaf": false
  , "Takeaway cup": false
  , "Mark as favorite": false
  , "Loyalty member": .guest {}
  }

type Done = [ "Order changed" :: Order, "Order placed" :: {} ]

orderEdited :: Order -> Aff Done
orderEdited order = pure $ ."Order changed" order

theUsual :: Order -> Aff Done
theUsual order = pure $ ."Order changed" $ order { "Drink" = ."Cappuccino" {}, "Size" = ."Medium" {}, "Milk" = ."Whole milk" {}, "Roast" = ."Medium" {}, "Sugar" = sugars 1.0, "Extra shot" = false, "Decaf" = false }

plainEspresso :: Order -> Aff Done
plainEspresso order = pure $ ."Order changed" $ order { "Drink" = ."Espresso" {}, "Size" = ."Small" {}, "Milk" = ."No milk" {}, "Sugar" = sugars 0.0, "Extra shot" = false, "Decaf" = false }

cupLine :: Order -> String
cupLine order =
  "Your cup: " <> caseText order."Size" <> " " <> caseText order."Drink"
    <> milkText order."Milk"
    <> ", " <> caseText order."Roast" <> " roast"
    <> (if order."Extra shot" then ", extra shot" else "")
    <> (if order."Decaf" then ", decaf" else "")
    <> sugarsText order."Sugar".current
    <> (if order."Takeaway cup" then ", to go" else "")
    <> " — " <> money (price order)

milkText :: Milk -> String
milkText = on (Proxy @"No milk") (\_ -> ", no milk") (\milk -> " with " <> toLower (caseText milk))

sugarsText :: Number -> String
sugarsText n
  | n == 0.0 = ""
  | n == 1.0 = ", 1 sugar"
  | otherwise = ", " <> toStringWith (fixed 0) n <> " sugars"

price :: Order -> Number
price { "Size": size, "Milk": milk, "Extra shot": extraShot, "Loyalty member": loyalty } = discounted (sizePrice size + milkPrice milk + (if extraShot then 0.5 else 0.0))
  where
  discounted p = match { member: \_ -> p * (1.0 - memberDiscount), guest: \_ -> p } loyalty

memberDiscount :: Number
memberDiscount = 0.1

sizePrice :: Size -> Number
sizePrice = match { "Small": \_ -> 3.0, "Medium": \_ -> 3.5, "Large": \_ -> 4.0 }

milkPrice :: Milk -> Number
milkPrice = match { "Whole milk": \_ -> 0.0, "Oat milk": \_ -> 0.4, "Almond milk": \_ -> 0.4, "No milk": \_ -> 0.0 }

money :: Number -> String
money n = "€" <> toStringWith (fixed 2) n

caffeineFraction :: Order -> Number
caffeineFraction { "Drink": drink, "Extra shot": extraShot, "Decaf": decaf }
  | decaf = 0.05
  | otherwise = min 1.0 (drinkShots drink + (if extraShot then 0.35 else 0.0))

drinkShots :: Drink -> Number
drinkShots = match { "Espresso": \_ -> 0.6, "Cappuccino": \_ -> 0.45, "Latte": \_ -> 0.3 }

sugars :: Number -> Sugar
sugars n = { current: n, min: noSugar, max: maxSugar, step: .discrete 1.0 }

noSugar :: Number
noSugar = 0.0

maxSugar :: Number
maxSugar = 4.0

placeOrder :: Order -> Aff Done
placeOrder _ = do
  delay (Milliseconds 800.0)
  pure $ ."Order placed" {}
