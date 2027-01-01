module Crud.MDC3 (crud) where

import Prelude ((#), ($), Unit)

import Crud (createPerson, deletePerson, entries, filterChanged, freshCatalogue, isSelected, personLine, pick, updatePerson)
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web (providedAt, text)
import PUI.Web.MDC3 (body, button, filledTextField, indeterminateLinearProgress, pickList')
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
      AnyOf.do
        pickList' @"Person picked" @"key" @"person" { selected: isSelected } entries $ text personLine
        button @"Create"
        button @"Update" # providedAt @"picked" @"selected"
        button @"Delete" # providedAt @"picked" @"selected"
      OneOf.do
        indeterminateLinearProgress # action @"Person picked" pick
        indeterminateLinearProgress # action @"Create" createPerson
        indeterminateLinearProgress # action @"Update" updatePerson
        indeterminateLinearProgress # action @"Delete" deletePerson
      capture @"Catalogue changed" ) # stepped
  # looped # with freshCatalogue # closed
