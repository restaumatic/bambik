module TicketDesk.Chat (ticketDesk) where

import Prelude (Unit, (#), ($))

import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Effect (Effect)
import PUI (focusArrayField, action, capture, closed, atArrayField, inCaseAt, looped, provided, providedAt, stepped, ticks, with)
import PUI.Chat (asks, asksWhich, confirmed, offers, option, reports, says, topic, working)
import PUI.Chat.Claude (claudeChat)
import QualifiedDo.Semigroupoid as Semigroupoid
import TicketDesk (addGuest, countDown, deskStage, emptyDesk, expiredLine, guestLine, heldLine, holdLine, holdSeats, holdStage, partyLine, partyRoom, pay, paymentLine, priceLine, releaseHold, releaseSeats, removalLine, removeGuest, startAgain, ticketsLine, warningLine)

ticketDesk :: Effect Unit
ticketDesk =
  claudeChat $ Semigroupoid.do
    topic "Cinema tickets"
    says priceLine
    ( Semigroupoid.do
      asksWhich @"Showing" $ OneOf.do
        option @"18:00"
        option @"21:00"
      topic "The party"
      ( Semigroupoid.do
        asks @"Name"
        asksWhich @"Ticket" $ OneOf.do
          option @"Adult"
          option @"Child"
          option @"Senior" ) # focusArrayField @"id" @"guests"
      ( Semigroupoid.do
        offers @"Add a guest" # provided @"room" partyRoom
        working # action @"Add a guest" addGuest
        capture @"Party changed" ) # stepped
      topic "Taking a guest off"
      ( Semigroupoid.do
        ( Semigroupoid.do
          says guestLine
          offers @"Remove" ) # atArrayField @"id" @"guests" @"guest"
        confirmed @"Remove" $ says removalLine
        working # action @"Remove" removeGuest
        capture @"Party changed" ) # stepped ) # inCaseAt @"party" @"stage"
    topic "The booking"
    says partyLine
    says warningLine
    says holdLine
    ( Semigroupoid.do
      offers @"Hold the seats" # provided @"ready" deskStage
      working # action @"Hold the seats" holdSeats
      reports @"Seats held" heldLine ) # stepped
    ( Semigroupoid.do
      offers @"Pay" # providedAt @"held" @"stage"
      confirmed @"Pay" $ says paymentLine
      working # action @"Pay" pay
      reports @"Tickets booked" ticketsLine ) # stepped
    ( Semigroupoid.do
      ticks @"Hold ran out" { ms: 10000.0 } # provided @"ending" holdStage
      working # action @"Hold ran out" releaseHold
      reports @"Hold expired" expiredLine ) # stepped
    ( Semigroupoid.do
      AnyOf.do
        offers @"Change the party" # providedAt @"held" @"stage"
        ticks @"Ten seconds passed" { ms: 10000.0 } # provided @"running" holdStage
        offers @"Book again" # providedAt @"booked" @"stage"
      OneOf.do
        working # action @"Change the party" releaseSeats
        working # action @"Ten seconds passed" countDown
        working # action @"Book again" startAgain
      capture @"Desk changed" ) # stepped
  # looped # with emptyDesk # closed
