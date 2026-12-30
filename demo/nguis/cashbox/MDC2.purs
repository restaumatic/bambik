module Cashbox.MDC2 (cashbox) where

import Prelude ((#), ($), Unit)

import Cashbox (balanceLine, moved, openedBalance, payCourier, payoutLine, refundLine, refundStandard, takeDeposit)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, closed, fold, folded)
import PUI.Web (text)
import PUI.Web.MDC2 (body, body1, button', confirmed, headline6, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid

cashbox :: Effect Unit
cashbox =
  body $ ( Semigroupoid.do
    headline6 $ text balanceLine
    AnyOf.do
      button' @"Refund a customer" { icon: "undo" }
      button' @"Pay the courier" { icon: "local_shipping" }
      button' @"Take a deposit" { icon: "savings" }
    confirmed @"Refund a customer" $ body1 $ text refundLine
    confirmed @"Pay the courier" $ body1 $ text payoutLine
    OneOf.do
      indeterminateLinearProgress # action @"Refund a customer" refundStandard
      indeterminateLinearProgress # action @"Pay the courier" payCourier
      indeterminateLinearProgress # action @"Take a deposit" takeDeposit )
  # folded ( fold @"balance" @"Cash moved" openedBalance moved )
  # closed
