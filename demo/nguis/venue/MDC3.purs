module Venue.MDC3 (venue) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import PUI (actedAt, actedOf, closed, looped, with)
import PUI.Web (inCaseAt, staticText, text, textAt)
import PUI.Web.MDC3 (body, bodyMedium, card, columnHeader, dataCell, dataRow, dataTable, filledTextField, group, labelLarge, list, listItem, option, segment, segmentedButton, select, sliderLive', titleLarge, titleMedium)
import QualifiedDo.Semigroupoid as Semigroupoid
import Venue (addressLine, dayLine, deliveryLine, signLine, tradingDays, trattoria, zoneLine)

venue :: Effect Unit
venue =
  body $ Semigroupoid.do
    filledTextField @"Name"
    select @"Cuisine" $ VariantToVariant.do
      option @"Italian"
      option @"Japanese"
      option @"Mexican"
    group @"Address" $ Semigroupoid.do
      filledTextField @"Street"
      filledTextField @"City"
    card $ Semigroupoid.do
      titleMedium $ staticText "Opening hours"
      dataTable "Opening hours"
        ( Semigroupoid.do
          columnHeader "Day"
          columnHeader "Trading"
          columnHeader "Opens"
          columnHeader "Closes" )
        ( ( dataRow $ Semigroupoid.do
          dataCell $ textAt @"day"
          dataCell $ segmentedButton @"Trading" $ VariantToVariant.do
            segment @"Open"
            segment @"Closed"
          dataCell $ filledTextField @"Opens" # inCaseAt @"Open" @"Trading"
          dataCell $ filledTextField @"Closes" # inCaseAt @"Open" @"Trading" ) # actedAt @"day" @"Opening hours" )
    group @"Delivery" $ Semigroupoid.do
      segmentedButton @"Service" $ VariantToVariant.do
        segment @"None"
        segment @"Own couriers"
        segment @"Partner"
      filledTextField @"Partner name" # inCaseAt @"Partner" @"Service"
      ( list $
        ( listItem $ Semigroupoid.do
          labelLarge $ text zoneLine
          sliderLive' @"Fee" { unit: "€" } ) # actedAt @"zone" @"zones" ) # inCaseAt @"Own couriers" @"Service"
    card $ Semigroupoid.do
      titleLarge $ text signLine
      bodyMedium $ text addressLine
      list $ ( listItem $ text dayLine ) # actedOf @"day" tradingDays
      bodyMedium $ text deliveryLine
  # looped # with trattoria # closed
