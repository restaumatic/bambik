module BackToSaved.HTML (backToSaved) where

import Prelude (Unit, (#), ($), (>>>))

import BackToSaved (fetchBooking, oneFewer, oneMore, partyLine, saveBooking, savedLine)
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (action, capture, captured, closed, fold, landed, load, looped, stepped)
import PUI.Web (cl, pageReady, staticText, text, windowFocused)
import PUI.Web.HTML (article, button, div, h2, indeterminateLinearProgress, mounted, output, p)
import QualifiedDo.Semigroupoid as Semigroupoid

backToSaved :: Effect Unit
backToSaved =
  mounted $ VariantToRecord.do
    pageReady
    windowFocused
  >>> ( article >>> cl "card" $ Semigroupoid.do
    h2 $ staticText "Your booking"
    ( Semigroupoid.do
      indeterminateLinearProgress # load fetchBooking
      output @"Booking fetched" captured ) # landed
    ( Semigroupoid.do
      p >>> cl "figure" $ text partyLine
      p >>> cl "caption" $ text savedLine
      ( Semigroupoid.do
        div >>> cl "actions" $ RecordToVariant.do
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
