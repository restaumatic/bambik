module Inbox.MDC3 (inbox) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Effect (Effect)
import Inbox (composeMessage, deleteMessage, deletionLine, fromLine, highlighted, inboxState, messageLine, mondayMail, openMessage, openMessages, sortBySender, sortBySubject, sortUnreadFirst, unreadLine)
import PUI (action, capture, closed, gatheredOf, looped, stepped, with)
import PUI.Web (inCase, staticText, text, textAt)
import PUI.Web.HTML (div, span)
import PUI.Web.MDC3 (body, bodyLarge, bodyMedium, bodySmall, confirmed, fab, headlineSmall, iconButton, indeterminateLinearProgress, listOfAt', menu, menuItem)
import QualifiedDo.Semigroupoid as Semigroupoid

inbox :: Effect Unit
inbox =
  body $ Semigroupoid.do
    bodySmall $ text unreadLine
    ( bodyLarge $ staticText "Inbox zero!" ) # inCase @"empty" inboxState
    ( Semigroupoid.do
      Interaction.do
        listOfAt' @"Message opened" @"id" @"messages" @"message" { selected: highlighted } $ span $ text messageLine
        div $
          ( Semigroupoid.do
            headlineSmall $ textAt @"subject"
            bodyMedium $ text fromLine
            bodyLarge $ textAt @"body"
            iconButton @"Delete message" "delete" ) # gatheredOf @"id" @"message" openMessages
        fab @"Compose" "edit"
        menu "Sort" $ Interaction.do
          menuItem @"By sender"
          menuItem @"By subject"
          menuItem @"Unread first"
      confirmed @"Delete message" $ bodyMedium $ text deletionLine
      Transaction.do
        indeterminateLinearProgress # action @"Message opened" openMessage
        indeterminateLinearProgress # action @"Delete message" deleteMessage
        indeterminateLinearProgress # action @"Compose" composeMessage
        indeterminateLinearProgress # action @"By sender" sortBySender
        indeterminateLinearProgress # action @"By subject" sortBySubject
        indeterminateLinearProgress # action @"Unread first" sortUnreadFirst
      Conclusion.do
        capture @"Message read"
        capture @"Mailbox changed"
        capture @"Messages sorted" ) # stepped
  # looped # with mondayMail # closed
