module ShoppingCart (Cart, CartLine, CartRow, Product, Quantity, addUnit, cartLines, lineStanding, lineTotalLine, morningShelf, removeUnit, returnEverything, setQuantity, shelf, shelfLine, shortLine, totalLine) where

import Prelude (const, map, min, mod, negate, otherwise, pure, show, ($), (*), (+), (-), (/), (/=), (<), (<>), (==), (>))

import Effect.Aff (Aff)

import Data.Array (any, find, foldl, filter, mapMaybe, snoc)
import Data.Maybe (Maybe(..), maybe)
import Data.Variant (match)

type Product = { name :: String, stock :: Int, unitPrice :: Int }

type Cart = { | CartRow () }

type CartRow r = ( order :: Array { product :: String, quantity :: Quantity }, products :: Array Product | r )

-- | A quantity as counted, or as written when it cannot be read as a whole number.
type Quantity = [ count :: Int, invalid :: String ]

type CartLine = { product :: String, "Qty" :: Quantity, stock :: Int, unitPrice :: Int }

morningShelf :: Cart
morningShelf =
  { order: []
  , products:
    [ { name: "Espresso", unitPrice: 350, stock: 12 }
    , { name: "Cappuccino", unitPrice: 450, stock: 12 }
    , { name: "Croissant", unitPrice: 320, stock: 3 }
    , { name: "Bagel", unitPrice: 280, stock: 4 }
    , { name: "Orange Juice", unitPrice: 400, stock: 6 }
    , { name: "Cheesecake", unitPrice: 550, stock: 2 }
    ]
  }

totalLine :: Cart -> String
totalLine cart = "Total: $" <> formatMoney (foldl (\sum l -> sum + units l."Qty" * l.unitPrice) 0 (cartLines cart))

shelf :: Cart -> Array Product
shelf { products } = filter (\p -> p.stock > 0) products

shelfLine :: Product -> String
shelfLine { name, unitPrice, stock } = name <> " · $" <> formatMoney unitPrice <> " · " <> show stock <> " in stock"

cartLines :: Cart -> Array CartLine
cartLines { order, products } = mapMaybe line order
  where
  line { product, quantity } = map (\p -> { product, "Qty": quantity, stock: p.stock, unitPrice: p.unitPrice }) (find (\p -> p.name == product) products)

lineTotalLine :: CartLine -> String
lineTotalLine { unitPrice, "Qty": quantity } = match
  { count: \n -> "$" <> formatMoney (n * unitPrice)
  , invalid: const "not a quantity"
  } quantity

-- | A line asks for more than the shelf had when what is left of its product is below zero.
lineStanding :: CartLine -> [ covered :: {}, short :: {} ]
lineStanding { stock } = if stock < 0 then .short {} else .covered {}

shortLine :: CartLine -> String
shortLine { stock } = " · " <> show (negate stock) <> " more than in stock"

addUnit :: { | CartRow ( added :: Product ) } -> Aff [ "Cart changed" :: Cart ]
addUnit { added: { name, stock }, order, products }
  | stock > 0 = pure $ ."Cart changed" $
    { products: restocked name (-1) products
    , order:
      if any (\l -> l.product == name) order then map (\l -> if l.product == name then l { quantity = .count (units l.quantity + 1) } else l) order
      else snoc order { product: name, quantity: .count 1 }
    }
  | otherwise = pure $ ."Cart changed" $ { order, products }

removeUnit :: { | CartRow ( line :: CartLine ) } -> Aff [ "Cart changed" :: Cart ]
removeUnit { line: { product: name }, order, products } = pure $ ."Cart changed" $
  { products: restocked name (min 1 (ordered name order)) products
  , order: mapMaybe oneFewer order
  }
  where
  oneFewer l
    | l.product == name = if units l.quantity > 1 then Just l { quantity = .count (units l.quantity - 1) } else Nothing
    | otherwise = Just l

-- | The quantity as the line has it now: a count below one takes the line
-- | off the cart, and what cannot be read is kept as written, counting
-- | no units.
setQuantity :: { | CartRow ( line :: CartLine ) } -> Aff [ "Cart changed" :: Cart ]
setQuantity { line: { product: name, "Qty": quantity }, order, products } = pure $ ."Cart changed" $
  { products: restocked name (ordered name order - units quantity) products
  , order: match
    { count: \n -> if n < 1 then filter (\l -> l.product /= name) order else written
    , invalid: const written
    } quantity
  }
  where
  written = map (\l -> if l.product == name then l { quantity = quantity } else l) order

returnEverything :: Cart -> Aff [ "Cart changed" :: Cart ]
returnEverything cart@{ order, products } = pure $ ."Cart changed" $ cart
  { products = map (\p -> p { stock = p.stock + ordered p.name order }) products
  , order = []
  }

-- | The units a quantity counts: none when it cannot be read, none below zero.
units :: Quantity -> Int
units = match { count: \n -> if n < 0 then 0 else n, invalid: const 0 }

ordered :: String -> Array { product :: String, quantity :: Quantity } -> Int
ordered name order = maybe 0 (\l -> units l.quantity) (find (\l -> l.product == name) order)

restocked :: String -> Int -> Array Product -> Array Product
restocked name by = map \p -> if p.name == name then p { stock = p.stock + by } else p

formatMoney :: Int -> String
formatMoney cents = show (cents / 100) <> "." <> pad (mod cents 100)
  where
  pad r = if r < 10 then "0" <> show r else show r
