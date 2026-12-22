module PizzaOrder.Chat (pizzaOrder) where

import Prelude (const, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PizzaOrder (addPizza, customerSpoke, lineLine, menu, openDoor, orderState, pizzaLine, placeOrder, placingLine, remarkLine, takeOneOff, totalLine, youSpoke)
import PUI (actedAt, action, capture, closed, edits, gatheredAt, gatheredOf, looped, stepped, with)
import PUI.Chat (Session, body, button, confirmed, group, heading, heard, item, list, paragraph, provided, said, staticText, status, text, working)
import QualifiedDo.Semigroupoid as Semigroupoid

pizzaOrder :: Effect Session
pizzaOrder =
  body $ Semigroupoid.do
    group @"Conversation" $ Semigroupoid.do
      list $
        ( item $ text remarkLine ) # actedAt @"nth" @"remarks"
      ( Semigroupoid.do
        AnyOf.do
          heard @"Customer" # edits @"Customer spoke"
          said @"You" # edits @"You spoke"
        OneOf.do
          working # action @"Customer spoke" customerSpoke
          working # action @"You spoke" youSpoke
        capture @"Remark noted" ) # stepped
    group @"Pizzeria" $ Semigroupoid.do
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
  # looped # with openDoor # closed
