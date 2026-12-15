module CircleDrawer.HTML (circleDrawer) where

import Prelude ((#), ($), (>>>), Unit, identity)

import CircleDrawer (adjustDiameter, canvasCircles, circleFill, clickCanvas, closeAdjustment, emptyCanvas, hover, menuPlacement, openMenu, redo, resizeSelected, selectedCircleLine, undo)
import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Effect (Effect)
import PUI (actedOf, action, capture, closed, edits, looped, stepped, with)
import PUI.Web (attrAt, attrWith, onClickedXY, onContextMenuXY, onHoveredXY, providedAt, staticText, text, (:=))
import PUI.Web.HTML (body, button, div, indeterminateLinearProgress, label, p, rangeInput)
import PUI.Web.SVG (circle, svg)
import QualifiedDo.Semigroupoid as Semigroupoid

circleDrawer :: Effect Unit
circleDrawer =
  body $ div $
    ( Semigroupoid.do
      Interaction.do
        ( div >>> "style" := frameFace $ Semigroupoid.do
          p $ text selectedCircleLine
          label $ Semigroupoid.do
            staticText "Diameter "
            rangeInput @"Diameter" # edits @"Diameter changed" ) # providedAt @"adjusting" @"mode"
        button @"Close" # providedAt @"adjusting" @"mode"
        ( div $ Interaction.do
          button @"Undo"
          button @"Redo" )
        ( div >>> "style" := "position: relative; max-width: 500px;" $ Interaction.do
          ( svg >>> "viewBox" := "0 0 500 300" >>> "style" := canvasFace $ Interaction.do
            ( onClickedXY @"Canvas clicked" @"at" $
              ( circle >>> "stroke" := "#333" >>> attrAt @"x" "cx" >>> attrAt @"y" "cy" >>> attrAt @"r" "r"
                >>> attrWith "fill" circleFill $ identity ) # actedOf @"key" canvasCircles )
            onHoveredXY @"Canvas hovered" @"at" identity
            onContextMenuXY @"Canvas context menu" @"at" identity )
          ( div >>> attrWith "style" menuPlacement $ div >>> "style" := menuFace $ button @"Adjust diameter.." ) # providedAt @"menu" @"mode" )
      Transaction.do
        indeterminateLinearProgress # action @"Diameter changed" resizeSelected
        indeterminateLinearProgress # action @"Canvas clicked" clickCanvas
        indeterminateLinearProgress # action @"Canvas hovered" hover
        indeterminateLinearProgress # action @"Canvas context menu" openMenu
        indeterminateLinearProgress # action @"Adjust diameter.." adjustDiameter
        indeterminateLinearProgress # action @"Close" closeAdjustment
        indeterminateLinearProgress # action @"Undo" undo
        indeterminateLinearProgress # action @"Redo" redo
      Conclusion.do
        capture @"Drawing changed"
        capture @"Circle pointed"
        capture @"Adjustment changed" ) # stepped
  # looped # with emptyCanvas # closed

canvasFace :: String
canvasFace = "border: 1px solid #ccc; display: block; margin: 10px 0; background: white; width: 100%; height: auto; touch-action: none;"

menuFace :: String
menuFace = "background: white; box-shadow: 0 2px 8px rgba(0, 0, 0, 0.3); border-radius: 4px; padding: 4px;"

frameFace :: String
frameFace = "border: 1px solid #ccc; padding: 8px; margin: 8px 0;"
