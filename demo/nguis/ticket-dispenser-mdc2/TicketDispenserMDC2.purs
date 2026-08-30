module TicketDispenserMDC2 (ticketDispenserMDC2) where

import Prelude (Unit, const, identity, show, (#), ($), (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Lens.Reel (reelE)
import Data.Profunctor.Row.VariantToRecord (unfolding)
import Effect (Effect)
import PUI (muted, mvu, projection, updated)
import PUI.Web.HTML (body, shownWhen, staticChrome, staticText, text, textAs)
import PUI.Web.MDC2 (body2, button, card, elevation20, headline3)
import QualifiedDo.Category as Category
import TicketDispenserLogic (displayOf, emptyQueue, firstTicket, issue, nextTicket, numberText)

ticketDispenserMDC2 :: Effect Unit
ticketDispenserMDC2 =
  body $
    elevation20 $
      card $ ( Category.do
          headline3 ( Category.do
              (staticText "—") # shownWhen @"waiting" displayOf
              ( RecordToRecord.do
                  staticChrome "#"
                  textAs @"numberText" numberText ) # shownWhen @"serving" displayOf ) # shown
          body2 ( Category.do
              (staticText "Press the button to draw the first ticket.") # shownWhen @"waiting" displayOf
              ( RecordToRecord.do
                  staticChrome "Now serving ticket "
                  textAs @"numberText" numberText
                  staticChrome "." ) # shownWhen @"serving" displayOf )
          ( Category.do
              button @"Take a number" {}
              (reelE issue nextTicket identity) # unfolding @"resume" firstTicket ) # updated const
      ) # mvu emptyQueue
