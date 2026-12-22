module Payment.Chat (payment) where

import Prelude ((#), ($))

import Effect (Effect)
import Payment (amountLine, chargeFlaky, statusLine, unpaidOrder)
import PUI (action, closed, looped, stepped, with)
import PUI.Chat (Session, body, button, heading, paragraph, providedAt, status, text, working)
import QualifiedDo.Semigroupoid as Semigroupoid

payment :: Effect Session
payment =
  body $ Semigroupoid.do
    heading $ text amountLine
    paragraph $ text statusLine
    ( Semigroupoid.do
      button @"Charge card" # providedAt @"pending" @"approval"
      working # action @"Charge card" chargeFlaky
      status @"Card charged" ) # stepped
  # looped # with unpaidOrder # closed
