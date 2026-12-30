module BackToSaved.HTML (backToSaved) where

import Prelude (Unit, (#), ($), (>>>))

import BackToSaved (fetchBooking, oneFewer, oneMore, partyLine, saveBooking, savedLine)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, feeds, looped, stepped)
import PUI.Web (pageReady, pageShown, staticText, text)
import PUI.Web.HTML (button, div, h2, indeterminateLinearProgress, mounted, output, p, strong)
import QualifiedDo.Semigroupoid as Semigroupoid

backToSaved :: Effect Unit
backToSaved =
  mounted $ OneOf.do
    pageReady @"Page shown"
    pageShown @"Page shown"
  >>> capture @"Page shown"
  >>> ( div $ Semigroupoid.do
    h2 $ staticText "Your booking"
    ( Semigroupoid.do
      feeds @"Page shown"
      indeterminateLinearProgress # action @"Page shown" fetchBooking
      output @"Booking fetched" )
    ( Semigroupoid.do
      p $ strong $ text partyLine
      p $ text savedLine
      ( Semigroupoid.do
        AnyOf.do
          button @"One fewer"
          button @"One more"
          button @"Save"
        OneOf.do
          indeterminateLinearProgress # action @"One fewer" oneFewer
          indeterminateLinearProgress # action @"One more" oneMore
          indeterminateLinearProgress # action @"Save" saveBooking
        capture @"Booking changed" ) # stepped ) # looped )
  # closed
