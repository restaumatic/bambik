module DeparturesMDC2 (departuresMDC2) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import DeparturesLogic (arrival, boardLine, boardOpening, tick, tickPeriod, updateLine)
import Effect (Effect)
import PUI (atField, dispatched, every, forProperty, muted, mvu)
import PUI.Web.HTML (shown, body, staticText, text, textAs)
import PUI.Web.MDC2 (body2, card, elevation20, list, listItem)
import QualifiedDo.Category as Category

departuresMDC2 :: Effect Unit
departuresMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          every tickPeriod tick
          ( Category.do
              list ( ( listItem $ RecordToRecord.do
                  textAs @"flight" boardLine ) ) # dispatched arrival
              body2 ( RecordToRecord.do
                  textAs @"update" updateLine ) # atField @"value" # forProperty ) # shown
      ) # mvu boardOpening
