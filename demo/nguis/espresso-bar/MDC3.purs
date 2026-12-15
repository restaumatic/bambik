module EspressoBar.MDC3 (espressoBar) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import EspressoBar (caffeineFraction, cupLine, placeOrder, plainEspresso, theUsual, usualOrder)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (staticText, text)
import PUI.Web.HTML (div)
import PUI.Web.MDC3 (body, bodyMedium, button', checkbox, chipSet, divider, filledTextField, filterChip, iconToggle, indeterminateLinearProgress, labelMedium, linearProgress, menu, menuItem, option, radio, radioButton, segment, segmentedButton, select, sliderLive, snackbar, tab, tabBar, toggleSwitch, tooltip, topAppBar)
import QualifiedDo.Semigroupoid as Semigroupoid

espressoBar :: Effect Unit
espressoBar =
  body $ topAppBar "Espresso Bar" $ Semigroupoid.do
    tabBar @"Drink" $ VariantToVariant.do
      tab @"Espresso"
      tab @"Cappuccino"
      tab @"Latte"
    filledTextField @"Name"
    segmentedButton @"Size" $ VariantToVariant.do
      segment @"Small"
      segment @"Medium"
      segment @"Large"
    select @"Milk" $ VariantToVariant.do
      option @"Whole milk"
      option @"Oat milk"
      option @"Almond milk"
      option @"No milk"
    radioButton @"Roast" $ VariantToVariant.do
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
        linearProgress caffeineFraction
    ( Semigroupoid.do
      Interaction.do
        menu "Presets" $ Interaction.do
          menuItem @"The usual"
          menuItem @"Plain espresso"
        button' @"Place order" { icon: "local_cafe" }
      Transaction.do
        indeterminateLinearProgress # action @"The usual" theUsual
        indeterminateLinearProgress # action @"Plain espresso" plainEspresso
        indeterminateLinearProgress # action @"Place order" placeOrder
      Conclusion.do
        capture @"Order preset"
        snackbar @"Order placed" ) # stepped
  # looped # with usualOrder # closed
