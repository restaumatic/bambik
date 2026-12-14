module Checkout.MDC3 (checkout) where

import Prelude ((#), ($), Unit)

import Checkout (cartLine, checkoutStage, freshOrder, orderPlaced, paymentLine, placedLine, shippingLine)
import Checkout.StepperMDC3 (step, stepper)
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (inCaseAt, provided, text)
import PUI.Web.MDC3 (body, bodyMedium, button', indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid

checkout :: Effect Unit
checkout =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      ( bodyMedium $ text cartLine ) # inCaseAt @"Cart" @"step"
      ( bodyMedium $ text shippingLine ) # inCaseAt @"Shipping" @"step"
      ( bodyMedium $ text paymentLine ) # inCaseAt @"Payment" @"step"
      stepper @"step" $ VariantToVariant.do
        step @"Cart"
        step @"Shipping"
        step @"Payment" ) # inCaseAt @"pending" @"status"
    ( Semigroupoid.do
      button' @"Place order" { icon: "shopping_cart_checkout" } # provided @"paying" checkoutStage
      indeterminateLinearProgress # action @"Place order" orderPlaced
      capture @"Order placed" ) # stepped
    ( bodyMedium $ text placedLine ) # inCaseAt @"placed" @"status"
  # looped # with freshOrder # closed
