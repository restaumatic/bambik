module Cells.MDC3 (cells) where

import Prelude (Unit, (#), ($), (>>>), const)

import Cells (columnHeaders, commit, edit, orderSheet, sheetRows)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import PUI (focusArrayOf, action, capture, closed, atArrayField, atArrayOf, looped, stepped, with)
import PUI.Web (providedAt, textAt, (:=))
import PUI.Web.HTML (div, inPlaceInput, table, td, tr)
import PUI.Web.MDC3 (body, doubleClickTile, indeterminateLinearProgress)
import QualifiedDo.Semigroupoid as Semigroupoid

cells :: Effect Unit
cells =
  body $ Semigroupoid.do
    div >>> "style" := "overflow: auto; max-height: 420px;" $
      table >>> "style" := "border-collapse: collapse; font-size: 13px;" $ Semigroupoid.do
        tr $ ( td >>> "style" := headerFace $ textAt @"text" ) # focusArrayOf @"key" (const columnHeaders)
        ( tr $ Semigroupoid.do
          td >>> "style" := headerFace $ textAt @"rowKey"
          ( td >>> "style" := cellFace $ AnyOf.do
            ( doubleClickTile @"Cell double-clicked" $ textAt @"text" ) # providedAt @"shown" @"mode"
            inPlaceInput @"Formula entered" @"Formula" # providedAt @"editing" @"mode" ) # atArrayField @"key" @"cells" @"cell" ) # atArrayOf @"rowKey" @"row" sheetRows
    OneOf.do
      indeterminateLinearProgress # action @"Cell double-clicked" edit
      indeterminateLinearProgress # action @"Formula entered" commit
    EachOf.do
      capture @"Cell opened"
      capture @"Sheet recalculated"
  # stepped # looped # with orderSheet # closed

headerFace :: String
headerFace = "border: 1px solid #ddd; background: #f4f4f4; padding: 2px 6px; position: sticky; top: 0;"

cellFace :: String
cellFace = "border: 1px solid #eee; padding: 0; min-width: 72px; height: 22px; cursor: cell;"
