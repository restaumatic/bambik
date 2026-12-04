module CircleDrawer.Bootstrap (circleDrawer) where

import Prelude ((#), ($), (>>>), Unit, identity)

import CircleDrawer (adjustDiameter, canvasCircles, circleFill, clickCanvas, closeAdjustment, emptyCanvas, hover, menuPlacement, openMenu, redo, resizeSelected, selectedCircleLine, undo)
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToRecord as VariantToRecord
import Effect (Effect)
import PUI (actedOf, closed, fold, foldInto, looped, settled, stepped, with)
import PUI.Web (attrAt, attrWith, cl, inCaseAt, onClickedXY, onContextMenuXY, onHoveredXY, providedAt, text, (:=))
import PUI.Web.Bootstrap (body, button, card, sliderLive)
import PUI.Web.HTML (div, p)
import PUI.Web.SVG (circle, svg)
import QualifiedDo.Semigroupoid as Semigroupoid

circleDrawer :: Effect Unit
circleDrawer =
  body $ Semigroupoid.do
    ( card $ Semigroupoid.do
        p $ text selectedCircleLine
        sliderLive @"Diameter" # settled resizeSelected ) # inCaseAt @"adjusting" @"mode"
    ( Semigroupoid.do
      RecordToVariant.do
        button @"Close" # providedAt @"adjusting" @"mode"
        ( div >>> cl "d-flex" >>> cl "gap-2" $ RecordToVariant.do
          button @"Undo"
          button @"Redo" )
        ( div >>> "style" := "position: relative; max-width: 500px;" $ RecordToVariant.do
          ( svg >>> "viewBox" := "0 0 500 300" >>> "style" := canvasFace $ RecordToVariant.do
            ( onClickedXY @"Canvas clicked" $
              ( circle >>> "stroke" := "#333" >>> attrAt @"x" "cx" >>> attrAt @"y" "cy" >>> attrAt @"r" "r"
                >>> attrWith "fill" circleFill $ identity ) # actedOf @"key" canvasCircles )
            onHoveredXY @"Canvas hovered" identity
            onContextMenuXY @"Canvas context menu" identity )
          ( div >>> attrWith "style" menuPlacement $ div >>> "style" := menuFace $ button @"Adjust diameter.." ) # providedAt @"menu" @"mode" )
      VariantToRecord.do
        foldInto @"Canvas clicked" clickCanvas
        foldInto @"Canvas hovered" hover
        foldInto @"Canvas context menu" openMenu
        fold @"Adjust diameter.." adjustDiameter
        fold @"Close" closeAdjustment
        fold @"Undo" undo
        fold @"Redo" redo ) # stepped
  # looped # with emptyCanvas # closed

canvasFace :: String
canvasFace = "border: 1px solid #ccc; display: block; margin: 10px 0; background: white; width: 100%; height: auto; touch-action: none;"

menuFace :: String
menuFace = "background: white; box-shadow: 0 2px 8px rgba(0, 0, 0, 0.3); border-radius: 4px; padding: 4px;"
