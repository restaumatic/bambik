module Inbox.MDC3 (inbox) where

import Prelude ((#), ($), Unit)

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import Inbox (composeMessage, deleteMessage, deletionLine, fromLine, highlighted, inboxState, messageLine, mondayMail, openMessage, openMessages, sortBySender, sortBySubject, sortUnreadFirst, unreadLine)
import PUI (action, capture, closed, atArrayOf, looped, stepped, with)
import PUI.Web (inCase, staticText, text, textAt)
import PUI.Web.HTML (div, span)
import PUI.Web.MDC3 (body, bodyLarge, bodyMedium, bodySmall, confirmed, fab, headlineSmall, iconButton, indeterminateLinearProgress, pickListAt', menu, menuItem)
import QualifiedDo.Semigroupoid as Semigroupoid

inbox :: Effect Unit
inbox =
  body $ Semigroupoid.do
    bodySmall $ text unreadLine
    ( bodyLarge $ staticText "Inbox zero!" ) # inCase @"empty" inboxState
    ( Semigroupoid.do
      AnyOf.do
        pickListAt' @"Message opened" @"id" @"messages" @"message" { selected: highlighted } $ span $ text messageLine
        div $
          ( Semigroupoid.do
            headlineSmall $ textAt @"subject"
            bodyMedium $ text fromLine
            bodyLarge $ textAt @"body"
            iconButton @"Delete message" "delete" ) # atArrayOf @"id" @"message" openMessages
        fab @"Compose" "edit"
        menu "Sort" $ AnyOf.do
          menuItem @"By sender"
          menuItem @"By subject"
          menuItem @"Unread first"
      confirmed @"Delete message" $ bodyMedium $ text deletionLine
      OneOf.do
        indeterminateLinearProgress # action @"Message opened" openMessage
        indeterminateLinearProgress # action @"Delete message" deleteMessage
        indeterminateLinearProgress # action @"Compose" composeMessage
        indeterminateLinearProgress # action @"By sender" sortBySender
        indeterminateLinearProgress # action @"By subject" sortBySubject
        indeterminateLinearProgress # action @"Unread first" sortUnreadFirst
      capture @"Inbox changed" ) # stepped
  # looped # with mondayMail # closed
