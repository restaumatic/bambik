module TicketDispenserMDC3 (ticketDispenserMDC3) where

import Prelude (Unit, const, identity, show, (#), ($), (<<<))

import Data.Profunctor.Row.RecordToRecord as RecordToRecord
import Data.Lens.Reel (reelE)
import Data.Profunctor.Row.VariantToRecord (unfolding)
import Effect (Effect)
import PUI (muted, mvu, projection, updated)
import PUI.Web.HTML (body, shownWhen, staticChrome, staticText, text, textAs)
import PUI.Web.MDC3 (bodyMedium, button, card, elevation5, displaySmall)
import QualifiedDo.Category as Category
import TicketDispenserLogic (displayOf, emptyQueue, firstTicket, issue, nextTicket, numberText)

ticketDispenserMDC3 :: Effect Unit
ticketDispenserMDC3 =
  body $
    elevation5 $
      card $ ( Category.do
          displaySmall ( Category.do
              (staticText "—") # shownWhen @"waiting" displayOf
              ( RecordToRecord.do
                  staticChrome "#"
                  textAs @"numberText" numberText ) # shownWhen @"serving" displayOf ) # shown
          bodyMedium ( Category.do
              (staticText "Press the button to draw the first ticket.") # shownWhen @"waiting" displayOf
              ( RecordToRecord.do
                  staticChrome "Now serving ticket "
                  textAs @"numberText" numberText
                  staticChrome "." ) # shownWhen @"serving" displayOf )
          ( Category.do
              button @"Take a number" {}
              (reelE issue nextTicket identity) # unfolding @"resume" firstTicket ) # updated const
      ) # mvu emptyQueue
