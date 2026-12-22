module PizzaOrder.Chat (pizzaOrder) where

import Prelude (const, (#), ($))

import Effect (Effect)
import PizzaOrder (addPizza, lineLine, menu, noPizzas, orderState, pizzaLine, placeOrder, placingLine, takeOneOff, totalLine)
import PUI (action, capture, closed, gatheredAt, gatheredOf, looped, stepped, with)
import PUI.Chat (Session, body, button, confirmed, heading, item, list, paragraph, provided, staticText, status, text, working)
import QualifiedDo.Semigroupoid as Semigroupoid

pizzaOrder :: Effect Session
pizzaOrder =
  body $ Semigroupoid.do
    heading $ staticText "Menu"
    ( Semigroupoid.do
      list $
        ( item $ Semigroupoid.do
          text pizzaLine
          button @"Add to the order" ) # gatheredOf @"name" @"pizza" (const menu)
      working # action @"Add to the order" addPizza
      capture @"Order changed" ) # stepped
    heading $ staticText "The order"
    ( Semigroupoid.do
      list $
        ( item $ Semigroupoid.do
          text lineLine
          button @"Take one off" ) # gatheredAt @"name" @"order" @"line"
      working # action @"Take one off" takeOneOff
      capture @"Order changed" ) # stepped
    paragraph $ text totalLine
    ( Semigroupoid.do
      button @"Place the order" # provided @"filled" orderState
      confirmed @"Place the order" $ paragraph $ text placingLine
      working # action @"Place the order" placeOrder
      status @"Order placed" ) # stepped
  # looped # with noPizzas # closed
