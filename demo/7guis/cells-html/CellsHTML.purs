module CellsHTML (cellsHTML) where

import Prelude (Unit, (#), ($), (<>), (>>>), (<<<))

import CellsLogic (commit, gridRows, orderSheet, selectCell, selectedName, selectedNameOf)
import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (field, foreach, forProperty, mvu, projection, settled, toCase, updated)
import PUI.Web.HTML (attrWith, body, clicked, div, input, label, p, shown, staticChrome, staticText, table, td, text, textAs, tr, (:=))
import QualifiedDo.Category as Category

cellsHTML :: Effect Unit
cellsHTML =
  body $ div $ ( Category.do
      ( p $ Category.do
          staticText "Cell "
          textAs @"selectedName" selectedNameOf )
      p ( label $ Category.do
          (staticText "Formula (e.g. =SUM(A0:A5)*2) ") # shown
          "size" := "32" $ input "text" # field @"Formula (e.g. =SUM(A0:A5)*2)" ) # settled commit
      ( div >>> "style" := "overflow: auto; max-height: 420px;" $
          ( table >>> "style" := "border-collapse: collapse; font-size: 13px;" $
              ( tr $ ( clicked ( td >>> attrWith "style" cellFace $ text @"text" # forProperty ) ) # foreach @"domKey" _.cells ) # foreach @"rowKey" gridRows ) # toCase @"cellClicked" _.key ) # updated (match { cellClicked: selectCell })
  ) # mvu orderSheet
cellFace :: { text :: String, kind :: [ header :: {}, cell :: {} ], status :: [ selected :: {}, unselected :: {} ] } -> String
cellFace { kind, status } = match
  { header: \_ -> "border: 1px solid #ddd; background: #f4f4f4; padding: 2px 6px; position: sticky; top: 0;"
  , cell: \_ -> "border: 1px solid #eee; padding: 2px 6px; min-width: 48px; height: 18px; cursor: cell;"
      <> match { selected: \_ -> " background: #cde;", unselected: \_ -> "" } status
  } kind
