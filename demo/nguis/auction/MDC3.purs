module Auction.MDC3 (auction) where

import Prelude ((#), ($), Unit)

import Auction (bidLine, openingBid, raiseTop, topLine)
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web (text)
import PUI.Web.MDC3 (body, bodyMedium, headlineSmall, indeterminateLinearProgress, sliderLive')
import QualifiedDo.Semigroupoid as Semigroupoid

auction :: Effect Unit
auction =
  body $ Semigroupoid.do
    bodyMedium $ text bidLine
    ( Semigroupoid.do
      sliderLive' @"Bid" { unit: "USD" } # edits @"Bid changed"
      indeterminateLinearProgress # action @"Bid changed" raiseTop
      capture @"Bid raised" ) # stepped
    headlineSmall $ text topLine
  # looped # with openingBid # closed
