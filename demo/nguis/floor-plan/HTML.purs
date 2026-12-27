module FloorPlan.HTML (floorPlan) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
import Effect (Effect)
import FloorPlan (carriedTop, clearTable, dropTable, eveningHall, hallTables, isBlocked, isPicked, isSeated, landingSpot, occupancyBar, occupancyLine, pickedLine, pickedState, seatGuests, tableTop)
import PUI (action, capture, closed, gatheredOf, looped, stepped, with)
import PUI.Web (cl, clWhen, dragged, onClickedXY, provided, text, textAt, (:=))
import PUI.Web.HTML (body, button, div, indeterminateLinearProgress, p)
import PUI.Web.SVG (circle, g, rect, staticRect, svg, translated, translatedAt)
import PUI.Web.SVG as SVG
import QualifiedDo.Semigroupoid as Semigroupoid

floorPlan :: Effect Unit
floorPlan =
  body $ div $
    ( Semigroupoid.do
      p $ text pickedLine
      ( Semigroupoid.do
        AnyOf.do
          svg >>> cl "hall" >>> "viewBox" := "0 0 600 400" $ Semigroupoid.do
            SVG.text >>> cl "occupancy" >>> "x" := "20" >>> "y" := "366" $ text occupancyLine
            svg >>> cl "seats" >>> "x" := "20" >>> "y" := "376" >>> "width" := "560" >>> "height" := "10"
              >>> "viewBox" := "0 0 1 1" >>> "preserveAspectRatio" := "none" $ Semigroupoid.do
              staticRect { x: 0.0, y: 0.0, width: 1.0, height: 1.0 }
              rect occupancyBar # cl "taken"
            g $
              ( g >>> cl "table" >>> clWhen isSeated "seated" >>> clWhen isPicked "picked" >>> translatedAt @"at" $
                onClickedXY @"Table grabbed" @"from" $ Semigroupoid.do
                  circle tableTop
                  SVG.text $ textAt @"number" ) # gatheredOf @"number" @"table" hallTables
            dragged @"Table grabbed" @"by" $
              g >>> cl "ghost" >>> clWhen isBlocked "blocked" >>> translated landingSpot $ circle carriedTop
          button @"Seat guests" # provided @"vacant" pickedState
          button @"Clear table" # provided @"taken" pickedState
        OneOf.do
          indeterminateLinearProgress # action @"Table grabbed" dropTable
          indeterminateLinearProgress # action @"Seat guests" seatGuests
          indeterminateLinearProgress # action @"Clear table" clearTable
        EachOf.do
          capture @"Hall rearranged"
          capture @"Table turned" ) # stepped )
  # looped # with eveningHall # closed
