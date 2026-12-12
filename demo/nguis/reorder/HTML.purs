module Reorder.HTML (reorder) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (actedAt, action, capture, closed, fold, looped, static, stepped, with)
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
      RecordToVariant.do
        button @"Rotate"
        button @"Shuffle"
      VariantToRecord.do
        fold @"Rotate" rotateSetlist
        ( Semigroupoid.do
          indeterminateLinearProgress # action @"Shuffle" shuffleSetlist
          capture @"Setlist shuffled" ) ) # stepped
  # looped # with openingSetlist # closed
