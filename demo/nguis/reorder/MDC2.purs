module Reorder.MDC2 (reorder) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Effect (Effect)
import PUI (acted, action, capture, closed, looped, static, stepped, with)
import PUI.Web (el, (:=))
import PUI.Web.MDC2 (body, button', filledTextField, group, indeterminateLinearProgress, list, listItem)
import QualifiedDo.Semigroupoid as Semigroupoid
import Reorder (openingSetlist, rotateSetlist, shuffleSetlist)

reorder :: Effect Unit
reorder =
  body $ Semigroupoid.do
    group @"Setlist" $ list $
      ( listItem $ Semigroupoid.do
        static (el "input" >>> "type" := "checkbox" >>> "aria-label" := "Mark track")
        filledTextField @"Title" ) # acted @"id"
    ( Semigroupoid.do
      Interaction.do
        button' @"Rotate" { icon: "sync" }
        button' @"Shuffle" { icon: "shuffle" }
      Transaction.do
        indeterminateLinearProgress # action @"Rotate" rotateSetlist
        indeterminateLinearProgress # action @"Shuffle" shuffleSetlist
      capture @"Setlist reordered" ) # stepped
  # looped # with openingSetlist # closed
