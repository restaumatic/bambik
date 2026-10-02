module InboxMDC3 (inboxMDC3) where

import Prelude ((#), ($), (<<<), Unit, const)

import Data.Profunctor.Row.RecordToVariant as RecordToVariant
import Data.Variant (match)
import Data.Variant.Case (is)
import Effect (Effect)
import InboxViewModel (blankInbox, composeMessage, deleteOpened, inboxZeroLine, keepMessages, mondayMail, openMessage, render, requestDelete, sortBySender, sortBySubject, sortUnreadFirst)
import PUI (modeled, mvu, observed, with)
import PUI.Web (copy, provided, shown)
import PUI.Web.HTML (span)
import PUI.Web.MDC3 (body, bodyLarge, bodyMedium, bodySmall, button, dialog, fab, headlineSmall, iconButton, listOf, menu, menuItem, snackbar)
import QualifiedDo.Semigroupoid as Semigroupoid

inboxMDC3 :: Effect Unit
inboxMDC3 =
  body $
    ( Semigroupoid.do
      ( bodySmall $ copy @"unreadLine" ) # shown
      ( RecordToVariant.do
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
          menuItem @"Unread first" {} ) # modeled (match { opened: openMessage, "Delete message": const requestDelete, "Delete": const deleteOpened, "Keep": const keepMessages, "Compose": const composeMessage, "By sender": const sortBySender, "By subject": const sortBySubject, "Unread first": const sortUnreadFirst }) render mondayMail
    ) # mvu blankInbox
