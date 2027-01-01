module TodoList.MDC3 (todoList) where

import Prelude ((#), ($), (>>>), Unit)

import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (action, capture, closed, looped, stepped, with)
import PUI.Web (clWhen, text, textAt)
import PUI.Web.HTML (span)
import PUI.Web.MDC3 (body, bodySmall, button, filledTextField', iconToggle, indeterminateLinearProgress, listItem, listWithin, segment, segmentedButton)
import QualifiedDo.Semigroupoid as Semigroupoid
import TodoList (addTodo, clearCompleted, isCompleted, itemsLeftLine, visibleEntries, weekendChores)

todoList :: Effect Unit
todoList =
  body $ Semigroupoid.do
    filledTextField' @"Todo" { hint: "What needs to be done?" }
    ( Semigroupoid.do
      button @"Add"
      indeterminateLinearProgress # action @"Add" addTodo
      capture @"Todo added" ) # stepped
    segmentedButton @"Visibility" $ OneOf.do
      segment @"All"
      segment @"Active"
      segment @"Completed"
    bodySmall $ text itemsLeftLine
    listWithin @"id" @"todos" visibleEntries $
      listItem $ Semigroupoid.do
        iconToggle @"Done" { onIcon: "check_circle", offIcon: "radio_button_unchecked" }
        span >>> clWhen isCompleted "todo-done" $ textAt @"title"
    ( Semigroupoid.do
      button @"Clear completed"
      indeterminateLinearProgress # action @"Clear completed" clearCompleted
      capture @"Completed cleared" ) # stepped
  # looped # with weekendChores # closed
