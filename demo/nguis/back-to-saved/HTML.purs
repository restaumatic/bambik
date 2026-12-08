module BackToSaved.HTML (backToSaved) where

import Prelude (Unit, (#), ($), (>>>))

import BackToSaved (fetchBooking, oneFewer, oneMore, partyLine, saveBooking, savedLine)
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (action, capture, captured, closed, fold, landed, load, looped, stepped)
import PUI.Web (pageReady, pageShown, staticText, text)
import PUI.Web.HTML (button, div, h2, indeterminateLinearProgress, mounted, output, p, strong)
import QualifiedDo.Semigroupoid as Semigroupoid

backToSaved :: Effect Unit
backToSaved =
  mounted $ VariantToRecord.do
    pageReady
    pageShown
  >>> ( div $ Semigroupoid.do
    h2 $ staticText "Your booking"
    ( Semigroupoid.do
      indeterminateLinearProgress # load fetchBooking
      output @"Booking fetched" captured ) # landed
    ( Semigroupoid.do
      p $ strong $ text partyLine
      p $ text savedLine
      ( Semigroupoid.do
        RecordToVariant.do
          button @"One fewer"
          button @"One more"
          button @"Save"
        VariantToRecord.do
          fold @"One fewer" oneFewer
          fold @"One more" oneMore
          ( Semigroupoid.do
            indeterminateLinearProgress # action @"Save" saveBooking
            capture @"Booking saved" ) ) # stepped ) # looped )
  # closed
