module Venue.MDC3 (venue) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (focusArray, closed, looped, with)
import PUI.Web (inCaseAt, text, textAt)
import PUI.Web.MDC3 (body, bodyMedium, card, columnHeader, dataCell, dataRow, dataTable, filledTextField, group, labelLarge, list, listAt, listItem, option, segment, segmentedButton, select, sliderLive', titleLarge)
import QualifiedDo.Semigroupoid as Semigroupoid
import Venue (addressLine, dayLine, deliveryLine, signLine, tradingDays, trattoria, zoneLine)

venue :: Effect Unit
venue =
  body $ Semigroupoid.do
    filledTextField @"Name"
    select @"Cuisine" $ OneOf.do
      option @"Italian"
      option @"Japanese"
      option @"Mexican"
    group @"Address" $ Semigroupoid.do
      filledTextField @"Street"
      filledTextField @"City"
    group @"Opening hours" $ dataTable "Opening hours"
      ( Semigroupoid.do
        columnHeader "Day"
        columnHeader "Trading"
        columnHeader "Opens"
        columnHeader "Closes" )
      ( ( dataRow $ Semigroupoid.do
        dataCell $ textAt @"day"
        dataCell $ segmentedButton @"Trading" $ OneOf.do
          segment @"Open"
          segment @"Closed"
        dataCell $ filledTextField @"Opens" # inCaseAt @"Open" @"Trading"
        dataCell $ filledTextField @"Closes" # inCaseAt @"Open" @"Trading" ) # focusArray @"day" )
    group @"Delivery" $ Semigroupoid.do
      segmentedButton @"Service" $ OneOf.do
        segment @"None"
        segment @"Own couriers"
        segment @"Partner"
      filledTextField @"Partner name" # inCaseAt @"Partner" @"Service"
      ( listAt @"zone" @"zones" $
        listItem $ Semigroupoid.do
          labelLarge $ text zoneLine
          sliderLive' @"Fee" { unit: "€" } ) # inCaseAt @"Own couriers" @"Service"
    card $ Semigroupoid.do
      titleLarge $ text signLine
      bodyMedium $ text addressLine
      list @"day" tradingDays $ listItem $ text dayLine
      bodyMedium $ text deliveryLine
  # looped # with trattoria # closed
