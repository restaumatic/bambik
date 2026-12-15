module Crud.MDC2 (crud) where

import Prelude ((#), ($), Unit)

import Crud (createPerson, deletePerson, entries, filterChanged, freshCatalogue, isSelected, personLine, pick, updatePerson)
import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web (providedAt, text)
import PUI.Web.MDC2 (body, button, filledTextField, indeterminateLinearProgress, listOf')
import QualifiedDo.Semigroupoid as Semigroupoid

crud :: Effect Unit
crud =
  body $ Semigroupoid.do
    ( Semigroupoid.do
      filledTextField @"Surname prefix" # edits @"Surname prefix edited"
      indeterminateLinearProgress # action @"Surname prefix edited" filterChanged
      capture @"Filter applied" ) # stepped
    filledTextField @"Name"
    filledTextField @"Surname"
    ( Semigroupoid.do
      Interaction.do
        listOf' @"Person picked" @"key" @"person" { selected: isSelected } entries $ text personLine
        button @"Create"
        button @"Update" # providedAt @"picked" @"selected"
        button @"Delete" # providedAt @"picked" @"selected"
      Transaction.do
        indeterminateLinearProgress # action @"Person picked" pick
        indeterminateLinearProgress # action @"Create" createPerson
        indeterminateLinearProgress # action @"Update" updatePerson
        indeterminateLinearProgress # action @"Delete" deletePerson
      Conclusion.do
        capture @"Person selected"
        capture @"People changed" ) # stepped
  # looped # with freshCatalogue # closed
