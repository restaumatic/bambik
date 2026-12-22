module Cashbox.Chat (cashbox) where

import Prelude ((#), ($))

import Cashbox (balanceLine, openedTill, payCourier, payoutLine, refundLine, refundStandard, takeDeposit)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import PUI (action, closed, looped, stepped, with)
import PUI.Chat (Session, body, button, confirmed, heading, paragraph, status, text, working)
import QualifiedDo.Semigroupoid as Semigroupoid

cashbox :: Effect Session
cashbox =
  body $ Semigroupoid.do
    heading $ text balanceLine
    ( Semigroupoid.do
      AnyOf.do
        button @"Refund a customer"
        button @"Pay the courier"
        button @"Take a deposit"
      confirmed @"Refund a customer" $ paragraph $ text refundLine
      confirmed @"Pay the courier" $ paragraph $ text payoutLine
      OneOf.do
        working # action @"Refund a customer" refundStandard
        working # action @"Pay the courier" payCourier
        working # action @"Take a deposit" takeDeposit
      EachOf.do
        status @"Cash paid out"
        status @"Cash taken in" ) # stepped
  # looped # with openedTill # closed
