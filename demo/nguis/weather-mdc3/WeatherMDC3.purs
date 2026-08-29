module WeatherMDC3 (weatherMDC3) where

import Prelude (Unit, identity, show, (#), ($), (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (action, atCase, forProperty, mvu, projection, toCase, updated)
import PUI.Web.HTML (body, shown, staticChrome, staticText, text, textAs)
import PUI.Web.MDC3 (bodyLarge, bodySmall, card, elevation5, displayLarge, headlineMedium, iconButton, indeterminateCircularProgress, listOf, simpleDialog)
import QualifiedDo.Category as Category
import WeatherLogic (atmosphereLine, conditionsLine, fetchReport, forecastRequests, isCurrent, rememberReport, servedReportsText, temperatureLine, temperatureText, warsawBulletin)

weatherMDC3 :: Effect Unit
weatherMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          ( Category.do
              listOf { selected: isCurrent } forecastRequests (text @"city") # toCase @"cityPicked" identity
              indeterminateCircularProgress @"busy" # action fetchReport # atCase @"cityPicked" ) # updated (match { reportServed: rememberReport })
          ( displayLarge $ RecordToRecord.do
              textAs @"temperatureLine" temperatureLine
              staticChrome " °C" ) # shown
          ( headlineMedium $ RecordToRecord.do
              textAs @"conditions" conditionsLine )
          ( bodyLarge $ RecordToRecord.do
              textAs @"atmosphere" atmosphereLine )
          ( bodySmall $ RecordToRecord.do
              staticChrome "Simulated service · "
              textAs @"servedReportsText" servedReportsText
              staticChrome " reports served" ) # shown
          ( Category.do
              iconButton @"About this dashboard" { icon: "info" }
              simpleDialog { title: "About this dashboard", confirm: "Got it" }
                ( bodyLarge ( RecordToRecord.do
                    staticChrome "A simulated weather service: canned per-city climate with slight variation per reading, served with a 800 ms delay. Reports served so far: "
                    textAs @"servedReportsText" servedReportsText
                    staticChrome "." )) # atCase @"About this dashboard" ) # shown
      ) # mvu warsawBulletin
