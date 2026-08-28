module WeatherMDC2 (weatherMDC2) where

import Prelude (Unit, identity, show, (#), ($), (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Variant (match)
import Effect (Effect)
import PUI (action, atCase, forProperty, mvu, projection, toCase, updated)
import PUI.Web.HTML (shown, body, staticText, text)
import PUI.Web.MDC2 (body1, caption, card, elevation20, headline1, headline5, iconButton, indeterminateCircularProgress, listOf, simpleDialog)
import QualifiedDo.Category as Category
import WeatherLogic (atmosphereLine, conditionsLine, fetchReport, forecastRequests, isCurrent, rememberReport, temperatureText, warsawBulletin)

weatherMDC2 :: Effect Unit
weatherMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          ( Category.do
              listOf { selected: isCurrent } forecastRequests (text @"city" _.city) # toCase @"cityPicked" identity
              indeterminateCircularProgress @"busy" # action fetchReport # atCase @"cityPicked" ) # updated (match { reportServed: rememberReport })
          ( headline1 $ RecordToRecord.do
              text @"report" (temperatureText <<< _.report)
              staticText " °C" ) # shown
          ( headline5 $ RecordToRecord.do
              text @"conditions" conditionsLine ) # shown
          ( body1 $ RecordToRecord.do
              text @"atmosphere" atmosphereLine ) # shown
          ( caption $ RecordToRecord.do
              staticText "Simulated service · "
              text @"servedReports" (show <<< _.servedReports)
              staticText " reports served" ) # shown
          ( Category.do
              iconButton @"About this dashboard" { icon: "info" }
              simpleDialog { title: "About this dashboard", confirm: "Got it" }
                ( body1 ( RecordToRecord.do
                    staticText "A simulated weather service: canned per-city climate with slight variation per reading, served with a 800 ms delay. Reports served so far: "
                    text @"servedReports" (show <<< _.servedReports)
                    staticText "." )) # atCase @"About this dashboard" ) # shown
      ) # mvu warsawBulletin
