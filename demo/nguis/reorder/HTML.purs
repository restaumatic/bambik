module Reorder.HTML (reorder) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Effect (Effect)
import PUI (actedAt, action, capture, closed, looped, static, stepped, with)
import PUI.Web (el, staticText, textAt, (:=))
import PUI.Web.HTML (body, button, dd, div, dl, dt, h3, indeterminateLinearProgress, input, label)
import QualifiedDo.Semigroupoid as Semigroupoid
import Reorder (openingSetlist, rotateSetlist, shuffleSetlist)

reorder :: Effect Unit
reorder =
  body $ div $ Semigroupoid.do
    h3 $ staticText "Setlist"
    dl $
      ( Semigroupoid.do
        dt $ Semigroupoid.do
          static (el "input" >>> "type" := "checkbox" >>> "aria-label" := "Mark track")
          textAt @"Title"
        dd $ label $ Semigroupoid.do
          staticText "Title "
          input @"Title" "text" ) # actedAt @"id" @"Setlist"
    ( Semigroupoid.do
      Interaction.do
        button @"Rotate"
        button @"Shuffle"
      Transaction.do
        indeterminateLinearProgress # action @"Rotate" rotateSetlist
        indeterminateLinearProgress # action @"Shuffle" shuffleSetlist
      capture @"Setlist reordered" ) # stepped
  # looped # with openingSetlist # closed
