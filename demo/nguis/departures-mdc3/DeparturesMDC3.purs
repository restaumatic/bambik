module DeparturesMDC3 (departuresMDC3) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import DeparturesLogic (arrival, boardLine, boardOpening, tick, tickPeriod, updateLine)
import Effect (Effect)
import PUI (atField, dispatched, every, forProperty, mvu)
import PUI.Web.HTML (shown, body, staticText, text)
import PUI.Web.MDC3 (bodyMedium, card, elevation5, list, listItem)
import QualifiedDo.Category as Category

departuresMDC3 :: Effect Unit
departuresMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          every tickPeriod tick
          ( Category.do
              list ( ( listItem $ RecordToRecord.do
                  text @"flight" boardLine ) # shown ) # dispatched arrival
              bodyMedium ( RecordToRecord.do
                  text @"update" updateLine ) # atField @"value" # forProperty ) # shown
      ) # mvu boardOpening
