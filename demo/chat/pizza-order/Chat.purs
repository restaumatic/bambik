module PizzaOrder.Chat (pizzaOrder) where

import Prelude (Unit, const, (#), ($))

import Effect (Effect)
import PizzaOrder (addPizza, lineLine, menu, noPizzas, orderState, pizzaLine, placeOrder, placedLine, placingLine, takeOneOff, totalLine)
import PUI (action, capture, closed, atArrayField, atArrayOf, looped, provided, stepped, with)
import PUI.Chat (confirmed, offers, reports, says, topic, working)
import PUI.Chat.Claude (claudeChat)
import QualifiedDo.Semigroupoid as Semigroupoid

pizzaOrder :: Effect Unit
pizzaOrder =
  claudeChat $ Semigroupoid.do
    topic "Menu"
    ( Semigroupoid.do
      ( Semigroupoid.do
        says pizzaLine
        offers @"Add to the order" ) # atArrayOf @"name" @"pizza" (const menu)
      working # action @"Add to the order" addPizza
      capture @"Order changed" ) # stepped
    topic "The order"
    ( Semigroupoid.do
      ( Semigroupoid.do
        says lineLine
        offers @"Take one off" ) # atArrayField @"name" @"order" @"line"
      working # action @"Take one off" takeOneOff
      capture @"Order changed" ) # stepped
    says totalLine
    ( Semigroupoid.do
      offers @"Place the order" # provided @"filled" orderState
      confirmed @"Place the order" $ says placingLine
      working # action @"Place the order" placeOrder
      reports @"Order placed" placedLine ) # stepped
  # looped # with noPizzas # closed
