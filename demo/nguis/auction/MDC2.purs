module Auction.MDC2 (auction) where

import Prelude ((#), ($), Unit)

import Auction (bidLine, openingBid, raiseTop, topLine)
import Effect (Effect)
import PUI (action, capture, closed, edits, looped, stepped, with)
import PUI.Web (text)
import PUI.Web.MDC2 (body, body2, headline6, indeterminateLinearProgress, sliderLive)
import QualifiedDo.Semigroupoid as Semigroupoid

auction :: Effect Unit
auction =
  body $ Semigroupoid.do
    body2 $ text bidLine
    ( Semigroupoid.do
      sliderLive @"Bid" # edits @"Bid changed"
      indeterminateLinearProgress # action @"Bid changed" raiseTop
      capture @"Bid raised" ) # stepped
    headline6 $ text topLine
  # looped # with openingBid # closed
