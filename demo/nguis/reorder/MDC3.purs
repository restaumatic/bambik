module Reorder.MDC3 (reorder) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (focusArray, action, capture, closed, looped, static, stepped, with)
import PUI.Web (el, (:=))
import PUI.Web.MDC3 (body, button', filledTextField, group, indeterminateLinearProgress, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid
import Reorder (openingSetlist, rotateSetlist, shuffleSetlist)

reorder :: Effect Unit
reorder =
  body $ Semigroupoid.do
    group @"Setlist" $ list $
      ( listItem $ Semigroupoid.do
        static (el "input" >>> "type" := "checkbox" >>> "aria-label" := "Mark track")
        filledTextField @"Title" ) # focusArray @"id"
    ( Semigroupoid.do
      AnyOf.do
        button' @"Rotate" { icon: "sync" }
        button' @"Shuffle" { icon: "shuffle" }
      OneOf.do
        indeterminateLinearProgress # action @"Rotate" rotateSetlist
        indeterminateLinearProgress # action @"Shuffle" shuffleSetlist
      capture @"Setlist reordered" ) # stepped
  # looped # with openingSetlist # closed
