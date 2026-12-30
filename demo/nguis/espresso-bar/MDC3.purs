module EspressoBar.MDC3 (espressoBar) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import EspressoBar (caffeineFraction, cupLine, orderEdited, placeOrder, plainEspresso, theUsual, usualOrder)
import PUI (acknowledged, action, closed, edits, folded, held)
import PUI.Web (staticText, text)
import PUI.Web.HTML (div)
import PUI.Web.MDC3 (body, bodyMedium, button', checkbox, chipSet, divider, filledTextField, filterChip, iconToggle, indeterminateLinearProgress, labelMedium, linearProgress, menu, menuItem, option, radio, radioButton, segment, segmentedButton, select, sliderLive, snackbar, tab, tabBar, toggleSwitch, tooltip, topAppBar)
import QualifiedDo.Semigroupoid as Semigroupoid

espressoBar :: Effect Unit
espressoBar =
  body $ ( topAppBar "Espresso Bar" $ Semigroupoid.do
    AnyOf.do
      ( Semigroupoid.do
        tabBar @"Drink" $ OneOf.do
          tab @"Espresso"
          tab @"Cappuccino"
          tab @"Latte"
        filledTextField @"Name"
        segmentedButton @"Size" $ OneOf.do
          segment @"Small"
          segment @"Medium"
          segment @"Large"
        select @"Milk" $ OneOf.do
          option @"Whole milk"
          option @"Oat milk"
          option @"Almond milk"
          option @"No milk"
        radioButton @"Roast" $ OneOf.do
          radio @"Light"
          radio @"Medium"
          radio @"Dark"
        sliderLive @"Sugar"
        chipSet $ Semigroupoid.do
          filterChip @"Extra shot"
          filterChip @"Decaf"
        toggleSwitch @"Takeaway cup"
        iconToggle @"Mark as favorite" { onIcon: "favorite", offIcon: "heart_plus" }
        checkbox @"Loyalty member" @"member" @"guest" # tooltip "Members get 10% off"
        divider $ Semigroupoid.do
          bodyMedium $ text cupLine
          div $ Semigroupoid.do
            labelMedium $ staticText "Caffeine"
            linearProgress caffeineFraction ) # edits @"Order edited"
      menu "Presets" $ AnyOf.do
        menuItem @"The usual"
        menuItem @"Plain espresso"
      button' @"Place order" { icon: "local_cafe" }
    OneOf.do
      indeterminateLinearProgress # action @"Order edited" orderEdited
      indeterminateLinearProgress # action @"The usual" theUsual
      indeterminateLinearProgress # action @"Plain espresso" plainEspresso
      indeterminateLinearProgress # action @"Place order" placeOrder
    snackbar @"Order placed" # acknowledged )
  # folded ( held @"Order changed" usualOrder ) # closed
