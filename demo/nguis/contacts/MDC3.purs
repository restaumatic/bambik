module Contacts.MDC3 (contacts) where

import Prelude ((#), ($), Unit)

import Contacts (addContact, addressBook, entries, entryLine, isPicked, pick, pickedContact, removePicked, summaryLine)
import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Effect (Effect)
import PUI (actedWithin, action, capture, closed, looped, stepped, with)
import PUI.Web (inCaseAt, providedAt, text)
import PUI.Web.HTML (div)
import PUI.Web.MDC3 (body, bodySmall, button', filledTextField, indeterminateLinearProgress, listOf', segment, segmentedButton)
import QualifiedDo.Semigroupoid as Semigroupoid

contacts :: Effect Unit
contacts =
  body $ Semigroupoid.do
    bodySmall $ text summaryLine
    ( Semigroupoid.do
      listOf' @"Contact picked" @"id" @"picked" { selected: isPicked } entries $ text entryLine
      indeterminateLinearProgress # action @"Contact picked" pick
      capture @"Contact selected" ) # stepped
    div $
      ( Semigroupoid.do
        segmentedButton @"Kind" $ VariantToVariant.do
          segment @"Person"
          segment @"Company"
        filledTextField @"Name"
        filledTextField @"Phone"
        filledTextField @"Tax number" # inCaseAt @"Company" @"Kind" ) # actedWithin @"id" @"contacts" pickedContact
    ( Semigroupoid.do
      Interaction.do
        button' @"New contact" { icon: "person_add" }
        button' @"Delete contact" { icon: "delete" } # providedAt @"picked" @"selected"
      Transaction.do
        indeterminateLinearProgress # action @"New contact" addContact
        indeterminateLinearProgress # action @"Delete contact" removePicked
      capture @"Contacts changed" ) # stepped
  # looped # with addressBook # closed
