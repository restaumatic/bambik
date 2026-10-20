module Registration.MDC2 (registration) where

import Prelude ((#), ($), Unit, const)

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (action, fold, joined3, looped, settled, with)
import PUI.Web.MDC2 (body, button', filledTextFieldValidated, filledTextFieldValidated', indeterminateLinearProgress, snackbar)
import QualifiedDo.Semigroupoid as Semigroupoid
import Registration (attempted, blankRegistration, checked, emailRefused, register)

registration :: Effect Unit
registration =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      filledTextFieldValidated @"Full name"
      filledTextFieldValidated @"Email"
      filledTextFieldValidated @"Confirm email"
      filledTextFieldValidated' @"Tickets" { hint: "A whole number, at least 1" } ) # settled checked # looped
    ( Semigroupoid.do
      button' @"Register" { icon: "how_to_reg" }
      indeterminateLinearProgress # action @"Register" register ) # joined3 @"Registered" @"Form incomplete" @"Email already registered"
    VariantToRecord.do
      snackbar @"Registered" (const blankRegistration)
      fold @"Form incomplete" attempted
      snackbar @"Email already registered" emailRefused
  # looped # with blankRegistration
