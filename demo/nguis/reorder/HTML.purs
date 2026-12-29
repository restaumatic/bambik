module Reorder.HTML (reorder) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (focusArrayAt, action, capture, closed, looped, static, stepped, with)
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
          input @"Title" "text" ) # focusArrayAt @"id" @"Setlist"
    ( Semigroupoid.do
      AnyOf.do
        button @"Rotate"
        button @"Shuffle"
      OneOf.do
        indeterminateLinearProgress # action @"Rotate" rotateSetlist
        indeterminateLinearProgress # action @"Shuffle" shuffleSetlist
      capture @"Setlist reordered" ) # stepped
  # looped # with openingSetlist # closed
