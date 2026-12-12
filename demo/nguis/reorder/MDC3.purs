module Reorder.MDC3 (reorder) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (actedAt, action, capture, closed, fold, looped, static, stepped, with)
import PUI.Web (el, staticText, (:=))
import PUI.Web.MDC3 (body, button', card, filledTextField, indeterminateLinearProgress, list, listItem, titleMedium)
import QualifiedDo.Semigroupoid as Semigroupoid
import Reorder (openingSetlist, rotateSetlist, shuffleSetlist)

reorder :: Effect Unit
reorder =
  body $ Semigroupoid.do
    card $ Semigroupoid.do
      titleMedium $ staticText "Setlist"
      list $
        ( listItem $ Semigroupoid.do
          static (el "input" >>> "type" := "checkbox")
          filledTextField @"Title" ) # actedAt @"id" @"Setlist"
    ( Semigroupoid.do
      RecordToVariant.do
        button' @"Rotate" { icon: "sync" }
        button' @"Shuffle" { icon: "shuffle" }
      VariantToRecord.do
        fold @"Rotate" rotateSetlist
        ( Semigroupoid.do
          indeterminateLinearProgress # action @"Shuffle" shuffleSetlist
          capture @"Setlist shuffled" ) ) # stepped
  # looped # with openingSetlist # closed
