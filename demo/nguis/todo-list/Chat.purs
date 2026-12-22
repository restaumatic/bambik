module TodoList.Chat (todoList) where

import Prelude ((#), ($))

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (actedWithin, action, capture, closed, looped, stepped, with)
import PUI.Chat (Session, body, button, checkbox, item, list, paragraph, radio, radiogroup, text, textAt, textbox, working)
import QualifiedDo.Semigroupoid as Semigroupoid
import TodoList (addTodo, clearCompleted, itemsLeftLine, visibleEntries, weekendChores)

todoList :: Effect Session
todoList =
  body $ Semigroupoid.do
    textbox @"Todo"
    ( Semigroupoid.do
      button @"Add"
      working # action @"Add" addTodo
      capture @"Todo added" ) # stepped
    radiogroup @"Visibility" $ OneOf.do
      radio @"All"
      radio @"Active"
      radio @"Completed"
    paragraph $ text itemsLeftLine
    list $
      ( item $ Semigroupoid.do
        checkbox @"Done"
        textAt @"title" ) # actedWithin @"id" @"todos" visibleEntries
    ( Semigroupoid.do
      button @"Clear completed"
      working # action @"Clear completed" clearCompleted
      capture @"Completed cleared" ) # stepped
  # looped # with weekendChores # closed
