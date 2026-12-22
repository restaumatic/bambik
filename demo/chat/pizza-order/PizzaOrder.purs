module PizzaOrder (Line, Order, Pizza, addPizza, lineLine, menu, noPizzas, orderState, pizzaLine, placeOrder, placedLine, placingLine, takeOneOff, totalLine) where

import Prelude (discard, map, pure, show, ($), (*), (+), (-), (/=), (<>), (==), (>))

import Data.Array (any, filter, null, snoc)
import Data.Foldable (sum)
import Effect.Aff (Aff, Milliseconds(..), delay)

-- | A pizza on the menu, its price in whole euros.
type Pizza = { name :: String, price :: Int }

-- | One pizza of the order, and how many of it.
type Line = { name :: String, price :: Int, count :: Int }

-- | What the pizzeria holds for a guest: the order so far.
type Order = { order :: Array Line }

-- | The order before anything is asked for.
noPizzas :: Order
noPizzas = { order: [] }

-- | What the pizzeria bakes.
menu :: Array Pizza
menu =
  [ { name: "Margherita", price: 9 }
  , { name: "Funghi", price: 11 }
  , { name: "Diavola", price: 12 }
  ]

-- | A pizza as the menu lists it.
pizzaLine :: Pizza -> String
pizzaLine { name, price } = name <> ", €" <> show price

-- | A line of the order: how many, of what, for how much.
lineLine :: Line -> String
lineLine { name, price, count } = show count <> " × " <> name <> ", €" <> show (count * price)

-- | What the order comes to.
totalLine :: Order -> String
totalLine { order }
  | null order = "Nothing ordered yet."
  | true = "Total: €" <> show (total order)

-- | An order can be placed once it holds a pizza.
orderState :: Order -> [ empty :: {}, filled :: {} ]
orderState { order } = if null order then .empty {} else .filled {}

-- | What the guest agrees to when the order is placed.
placingLine :: Order -> String
placingLine { order } = "The kitchen starts baking, and €" <> show (total order) <> " is due on delivery."

-- | What placing left: the kitchen has the order, and the guest's is
-- | empty again.
placedLine :: Order -> String
placedLine _ = "The kitchen has the order and is baking. The next order starts empty."

-- | One more of the pizza: a line of its own the first time, one more on its line after.
addPizza :: { pizza :: Pizza, order :: Array Line } -> Aff [ "Order changed" :: Order ]
addPizza { pizza, order } = pure $ ."Order changed" $
  { order:
      if any (\line -> line.name == pizza.name) order then map (\line -> if line.name == pizza.name then line { count = line.count + 1 } else line) order
      else snoc order { name: pizza.name, price: pizza.price, count: 1 }
  }

-- | One fewer of the line's pizza; the last one takes the line with it.
takeOneOff :: { line :: Line, order :: Array Line } -> Aff [ "Order changed" :: Order ]
takeOneOff { line, order } = pure $ ."Order changed" $
  { order:
      if line.count > 1 then map (\other -> if other.name == line.name then other { count = other.count - 1 } else other) order
      else filter (\other -> other.name /= line.name) order
  }

-- | The kitchen takes the order, and the next one starts empty.
placeOrder :: Order -> Aff [ "Order placed" :: Order ]
placeOrder _ = do
  delay (Milliseconds 600.0)
  pure $ ."Order placed" noPizzas

total :: Array Line -> Int
total order = sum (map (\{ price, count } -> count * price) order)
