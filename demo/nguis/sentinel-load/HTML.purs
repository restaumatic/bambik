module SentinelLoad.HTML (sentinelLoad) where

import Prelude (Unit, (#), ($), (>>>))

import Effect (Effect)
import PUI (actedAt, captured, closed, landed, load)
import PUI.Web (sentinel, text, textAt)
import PUI.Web.HTML (h2, indeterminateLinearProgress, li, mounted, output, ul)
import QualifiedDo.Semigroupoid as Semigroupoid
import SentinelLoad (nextPage, pageLine)

sentinelLoad :: Effect Unit
sentinelLoad =
  mounted $ sentinel >>> Semigroupoid.do
    ( Semigroupoid.do
      indeterminateLinearProgress # load nextPage
      output @"Page fetched" captured ) # landed
    h2 $ text pageLine
    ul $ ( li $ textAt @"title" ) # actedAt @"title" @"rows"
  # closed
