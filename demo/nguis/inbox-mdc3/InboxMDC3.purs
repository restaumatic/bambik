module InboxMDC3 (inboxMDC3) where

import Prelude ((#), ($), (<<<), Unit)

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Profunctor.Row.VariantToVariant as VariantToVariant
import Data.Variant.Case (is)
import Effect (Effect)
import InboxViewModel (composeMessage, deleteOpened, deletionState, inboxZeroLine, keepMessages, mailboxRows, mondayMail, openMessage, openedView, requestDelete, sortBySender, sortBySubject, sortUnreadFirst, unreadLine)
import PUI (folded, into, looping, observed, stepping, steppingWith, with)
import PUI.Web (copy, provided, shown)
import PUI.Web.HTML (span)
import PUI.Web.MDC3 (body, bodyLarge, bodyMedium, bodySmall, button, dialog, fab, headlineSmall, iconButton, listOf, menu, menuItem, snackbar)
import QualifiedDo.Semigroupoid as Semigroupoid

inboxMDC3 :: Effect Unit
inboxMDC3 =
  body $
    ( Semigroupoid.do
      folded mondayMail
      RecordToRecord.do
        unreadLine # into @"unreadLine"
        mailboxRows # into @"messages"
        openedView # into @"opened"
        deletionState # into @"deletion"
      ( bodySmall $ copy @"unreadLine" ) # shown
      RecordToVariant.do
        listOf @"opened" @"id" @Int { selected: is @"highlighted" <<< _.emphasis } _.messages ( span $ copy @"line" # shown )
        ( Semigroupoid.do
          headlineSmall (copy @"subjectLine") # shown
          bodyMedium (copy @"fromLine") # shown
          bodyLarge (copy @"bodyText") # shown
          iconButton @"Delete message" {} "delete" ) # provided @"reading" _.opened
        ( Semigroupoid.do
          ( dialog @"Delete the last message?" $ RecordToVariant.do
            button @"Delete" {} # with {}
            button @"Keep" {} # with {} ) # provided @"confirming" _.deletion
          snackbar @"Delete" inboxZeroLine # observed )
        fab @"Compose" {} "edit"
        menu @"Sort" $ RecordToVariant.do
          menuItem @"By sender" {}
          menuItem @"By subject" {}
          menuItem @"Unread first" {}
      VariantToVariant.do
        openMessage # steppingWith @"opened"
        requestDelete # stepping @"Delete message"
        deleteOpened # stepping @"Delete"
        keepMessages # stepping @"Keep"
        composeMessage # stepping @"Compose"
        sortBySender # stepping @"By sender"
        sortBySubject # stepping @"By subject"
        sortUnreadFirst # stepping @"Unread first"
    ) # looping
