module ShoppingCart (Cart, CartLine, CartRow, Product, addUnit, cartLines, lineTotalLine, morningShelf, quantityLine, removeUnit, returnEverything, shelf, shelfLine, totalLine) where

import Prelude (map, mod, negate, otherwise, pure, show, ($), (*), (+), (-), (/), (<), (<>), (==), (>))

import Effect.Aff (Aff)

import Data.Array (any, find, foldl, filter, mapMaybe, snoc)
import Data.Maybe (Maybe(..), maybe)

type Product = { name :: String, stock :: Int, unitPrice :: Int }

type Cart = { | CartRow () }

type CartRow r = ( order :: Array { product :: String, quantity :: Int }, products :: Array Product | r )

type CartLine = { product :: String, quantity :: Int, unitPrice :: Int }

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
totalLine cart = "Total: $" <> formatMoney (foldl (\sum l -> sum + l.quantity * l.unitPrice) 0 (cartLines cart))

shelf :: Cart -> Array Product
shelf { products } = filter (\p -> p.stock > 0) products

shelfLine :: Product -> String
shelfLine { name, unitPrice, stock } = name <> " · $" <> formatMoney unitPrice <> " · " <> show stock <> " in stock"

cartLines :: Cart -> Array CartLine
cartLines { order, products } = mapMaybe line order
  where
  line { product, quantity } = map (\p -> { product, quantity, unitPrice: p.unitPrice }) (find (\p -> p.name == product) products)

quantityLine :: CartLine -> String
quantityLine { quantity } = show quantity

lineTotalLine :: CartLine -> String
lineTotalLine { unitPrice, quantity } = "$" <> formatMoney (quantity * unitPrice)

addUnit :: { | CartRow ( added :: Product ) } -> Aff [ "Cart changed" :: Cart ]
addUnit { added: { name, stock }, order, products }
  | stock > 0 = pure $ ."Cart changed" $
    { products: restocked name (-1) products
    , order:
      if any (\l -> l.product == name) order then map (\l -> if l.product == name then l { quantity = l.quantity + 1 } else l) order
      else snoc order { product: name, quantity: 1 }
    }
  | otherwise = pure $ ."Cart changed" $ { order, products }

removeUnit :: { | CartRow ( removed :: CartLine ) } -> Aff [ "Cart changed" :: Cart ]
removeUnit { removed: { product: name }, order, products } = pure $ ."Cart changed" $
  { products: restocked name 1 products
  , order: mapMaybe oneFewer order
  }
  where
  oneFewer l
    | l.product == name = if l.quantity == 1 then Nothing else Just l { quantity = l.quantity - 1 }
    | otherwise = Just l

returnEverything :: Cart -> Aff [ "Cart changed" :: Cart ]
returnEverything cart@{ order, products } = pure $ ."Cart changed" $ cart
  { products = map (\p -> p { stock = p.stock + maybe 0 _.quantity (find (\l -> l.product == p.name) order) }) products
  , order = []
  }

restocked :: String -> Int -> Array Product -> Array Product
restocked name units = map \p -> if p.name == name then p { stock = p.stock + units } else p

formatMoney :: Int -> String
formatMoney cents = show (cents / 100) <> "." <> pad (mod cents 100)
  where
  pad r = if r < 10 then "0" <> show r else show r
