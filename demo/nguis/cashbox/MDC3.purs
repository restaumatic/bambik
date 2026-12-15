module Cashbox.MDC3 (cashbox) where

import Prelude ((#), ($), Unit)

import Cashbox (balanceLine, openedTill, payCourier, payoutLine, refundLine, refundStandard, takeDeposit)
import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (text)
import PUI.Web.MDC3 (body, bodyLarge, button', confirmed, headlineSmall, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid

cashbox :: Effect Unit
cashbox =
  body $ Semigroupoid.do
    headlineSmall $ text balanceLine
    ( Semigroupoid.do
      Interaction.do
        button' @"Refund a customer" { icon: "undo" }
        button' @"Pay the courier" { icon: "local_shipping" }
        button' @"Take a deposit" { icon: "savings" }
      confirmed @"Refund a customer" $ bodyLarge $ text refundLine
      confirmed @"Pay the courier" $ bodyLarge $ text payoutLine
      Transaction.do
        indeterminateLinearProgress # action @"Refund a customer" refundStandard
        indeterminateLinearProgress # action @"Pay the courier" payCourier
        indeterminateLinearProgress # action @"Take a deposit" takeDeposit
      Conclusion.do
        capture @"Cash paid out"
        capture @"Cash taken in" ) # stepped
  # looped # with openedTill # closed
