module Diner.View.Kitchen (kitchen) where

import Prelude ((#), ($))

import Data.Profunctor.Row.RecordToVariant as Interaction
import Data.Profunctor.Row.VariantToVariant as Transaction
import Data.Profunctor.Row.VariantToRecord as Conclusion
import Diner (Diner, Line, Ticket, TicketRow, clockPeriod, isFirstPage, isLastPage, isPlated, itemLine, kitchenState, markReady, nextPage, paceFace, pageLine, plateDish, previousPage, readyLine, ticketLine, ticketState, ticketsPage, waitLine)
import Diner.Design (dense, heading, headline, note, pager, station)
import PUI (PUI, action, capture, gatheredOf, stepped)
import PUI.Web (Web, attrWith, inCase, inCaseAt, provided, text, timestamped)
import PUI.Web.MDC3 (bodyMedium, button', card, confirmed', icon, indeterminateLinearProgress, labelLarge, layoutCell, layoutGrid, listOfAt')
import QualifiedDo.Semigroupoid as Semigroupoid

kitchen :: PUI Web Diner Diner
kitchen =
  station $ Semigroupoid.do
    note "Wszystko ugotowane, kuchnia czeka na zamówienia" # inCase @"cleared" kitchenState
    ( Semigroupoid.do
      layoutGrid $ ( layoutCell 4 $ ticket ) # gatheredOf @"number" @"ticket" ticketsPage
      confirmed' @"Zamówienie gotowe" { cancel: "Nie, jeszcze nie gotowe" } $ bodyMedium $ text readyLine
      Transaction.do
        indeterminateLinearProgress # action @"Pozycja wydana" plateDish
        indeterminateLinearProgress # action @"Zamówienie gotowe" markReady
      Conclusion.do
        capture @"Danie na talerzu"
        capture @"Zamówienie na wydawce" ) # stepped
    pager pageLine { isFirst: isFirstPage, isLast: isLastPage, next: nextPage, previous: previousPage } # inCase @"busy" kitchenState

ticket :: PUI Web Ticket [ "Pozycja wydana" :: { | TicketRow ( line :: Line ) }, "Zamówienie gotowe" :: Ticket ]
ticket =
  card $ Semigroupoid.do
    headline $ Semigroupoid.do
      heading ticketLine
      ( labelLarge $ text waitLine ) # attrWith "style" paceFace # timestamped @"time" clockPeriod
    Interaction.do
      ( listOfAt' @"Pozycja wydana" @"dish" @"lines" @"line" { selected: isPlated } ticketItem ) # dense
      button' @"Zamówienie gotowe" { icon: "room_service" } # provided @"plated" ticketState

ticketItem :: PUI Web Line Line
ticketItem = Semigroupoid.do
  icon "check_circle" # inCaseAt @"plated" @"state"
  icon "radio_button_unchecked" # inCaseAt @"ordered" @"state"
  text itemLine
