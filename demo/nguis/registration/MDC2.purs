module Registration.MDC2 (registration) where

import Prelude ((#), ($), Unit, const)

import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (action, fold, joined3, looped, with)
import PUI.Web.MDC2 (body, button', feedback, filledTextField, filledTextField', indeterminateLinearProgress, snackbar)
import QualifiedDo.Semigroupoid as Semigroupoid
import Registration (attempted, blankRegistration, confirmationFeedback, emailFeedback, emailRefused, nameFeedback, register, ticketsFeedback)

registration :: Effect Unit
registration =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      filledTextField @"Full name" # feedback @"fine" nameFeedback
      filledTextField @"Email" # feedback @"fine" emailFeedback
      filledTextField @"Confirm email" # feedback @"fine" confirmationFeedback
      filledTextField' @"Tickets" { hint: "A whole number, at least 1" } # feedback @"fine" ticketsFeedback
    ) # looped
    ( Semigroupoid.do
      button' @"Register" { icon: "how_to_reg" }
      indeterminateLinearProgress # action @"Register" register ) # joined3 @"Registered" @"Form incomplete" @"Email already registered"
    VariantToRecord.do
      snackbar @"Registered" (const blankRegistration)
      fold @"Form incomplete" attempted
      snackbar @"Email already registered" emailRefused
  # looped # with blankRegistration
